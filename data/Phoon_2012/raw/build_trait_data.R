# Phoon_2012: Olacaceae, Flora of Peninsular Malaysia ser. II vol. 3,
# pp. 299-329.
#
# Input:   the clauses typed below from the text layer of Olacaceae.pdf
#          (inst/extdata/myflora/FPM/); raw/section_text.csv (Distribution,
#          Ecology, Uses, ... paragraphs, verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Phoon_2012/raw/build_trait_data.R
#
# "--" stands for the printed range dash and " x " for the multiplication
# sign.

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
id <- "Phoon_2012"
page_offset <- 292L # printed page minus pdf page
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
PM <- "Peninsular Malaysia"
upper <- "upper surface"
lower <- "lower surface"
no_thorns <- function(term = "without thorns") {
  k("plant_physical_defence_structures", term, "absent")
}
thorn <- function(term, q = NULL) {
  k("plant_physical_defence_structures", term, "thorn", q = q)
}
drupe <- k("fruit_type")
stigma <- function(x) {
  n(
    "flower_structural_carpels_count",
    x,
    note = "Carpel number from the stigma lobes (placentation not axile)."
  )
}
ovule_1 <- n("flower_ovules_per_functional_carpel_count", "1")
free_central <- k(
  "flower_gynoecium_placentation",
  "free-central",
  "free_central"
)
basal <- k("flower_gynoecium_placentation", "basal", "basal")
half_inferior <- k("flower_ovary_position", "half inferior", "half_inferior")
slender <- k("petiole_shape", "slender", "slender")
bracteole <- function(x) lw("flower_bracteole", x)
ovary_size <- function(x) lw("flower_ovary", x)
garlic <- "plant | description | garlic smell"
narrowed <- "leaf | shape | base narrowed has no level"
veins <- c("lateral veins | count", "lateral veins | surface | relief")
incomplete <- "ovary | count | cells of an incompletely septate ovary"
laos <- "from a Laos specimen (Harmand 1322), outside the region"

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
  P(299),
  C("Trees, shrubs, rarely climbers", k("plant_growth_form")),
  C(
    "some hemiparasitic (Olax, Ximenia)",
    "plant | description | hemiparasitic genera"
  ),
  C(
    "occasionally with tendrils (Erythropalum) or thorns (Olax, Ximenia)",
    "plant | armature | tendrils or thorns in named genera"
  ),
  C(
    "Without stipules",
    k("leaf_stipule_presence", "without stipules", "stipule_absent")
  ),
  C(
    "Leaves spirally arranged or alternate, rarely distichous",
    k("leaf_arrangement"),
    k("leaf_phyllotaxis")
  ),
  C("simple", k("leaf_compoundness")),
  C("petiolate", k("leaf_petiole_presence", "petiolate", "petiole_present")),
  C("entire", k("leaf_margin")),
  C("glabrous", k("leaf_hairs_adult_leaves")),
  C(
    "occasionally with finely tuberculate surfaces",
    "leaf | surface | tuberculate"
  ),
  C(
    "penniveined, occasionally 3--5-pliveined",
    "leaf | venation"
  ),
  C(
    "Inflorescences axillary, cymes, racemes or branched spikes, often in fascicles, rarely flowers solitary",
    k("inflorescence_type")
  ),
  C(
    "Flowers bisexual, rarely unisexual",
    k("flower_structural_sex_type")
  ),
  C(
    "(monoecious or androdioecious)",
    k(
      "sex_type",
      "monoecious androdioecious",
      "monoecious androdioecious",
      q = "rarely",
      note = "Aside to 'rarely unisexual'."
    )
  ),
  C(
    "homostylous, rarely heterostylous",
    "style | description | heterostyly"
  ),
  C("usually actinomorphic", k("flower_perianth_symmetry")),
  C("3--7-merous", "flower | count | merism of calyx and corolla together"),
  C(
    "calyx small, usually cupular, 3--7-dentate or -lobed, usually connate at base",
    "calyx | shape",
    "calyx | division"
  ),
  C(
    "petals 3--6, free or connate at base, valvate, caducous",
    n("flower_perianth_merism", "3--6"),
    petal_fusion("free connate", "free connate"),
    "petals | persistence"
  ),
  C(
    "nectary cup-like or annular (elsewhere of free glands, or rarely accrescent and eventually covering the fruit)",
    "disc | description"
  ),
  C(
    "stamens 4--15, epipetalous or occasionally episepalous",
    n("flower_fertile_stamens_count", "4--15"),
    "stamens | arrangement | epipetalous"
  ),
  C("with or without a connective", "anthers | presence | connective"),
  C(
    "anthers basifixed or dorsifixed",
    k("flower_anther_attachment")
  ),
  C(
    "locules 2(--1), splitting longitudinally",
    k(
      "flower_anther_dehiscence",
      "splitting longitudinally",
      "longitudinal_slit"
    ),
    "anthers | count | locules"
  ),
  C("staminodes rarely present", "staminodes | presence"),
  C(
    "ovary usually superior, occasionally half inferior (elsewhere rarely inferior)",
    k("flower_ovary_position", "superior", "superior", q = "usually"),
    k(
      "flower_ovary_position",
      "half inferior",
      "half_inferior",
      q = "occasionally"
    )
  ),
  C(
    "either 1-locular with 2--3(--7) ovules pendent from the apex of a central free placenta, or partially 3--5(--7)-locular at base, each locule with a single ovule hanging from the inner angle",
    "ovary | count | locules and ovules, two alternatives"
  ),
  C(
    "style when present conical, columnar or filiform",
    k(
      "flower_style_shape",
      "conical filiform",
      "conical filiform"
    ),
    "style | shape | columnar has no level"
  ),
  C("stigma minute, shortly 3--5-lobed", "stigma | division"),
  C(
    "ovule anatropous, usually 2 or 1 integuments, or without an integument (parasitic species)",
    "ovules | description"
  ),
  C("Fruit a drupe", drupe),
  C("exocarp thin and fleshy", k("fruit_fleshiness")),
  C("endocarp crustaceous to woody", "fruit | texture | endocarp"),
  C(
    "calyx persistent, occasionally expanding and accrescent with fruit and becoming fleshy (Erythropalum, Olax and Strombosia) or expanding and recurved then forming a \u2018skirt\u2019 (Harmandia)",
    "calyx | persistence | in fruit"
  ),
  C("Seed 1", n("seeds_per_fruit", "1")),
  C(
    "testa thin, endosperm copious, starchy and/or oily, embryo minute",
    "seed | description | testa, endosperm and embryo"
  )
)

anacolosa <- taxon(
  "Anacolosa",
  "genus",
  P(301),
  C("Trees, treelets or shrubs", k("plant_growth_form")),
  C("without a strong garlic smell", garlic),
  C("without tendrils or thorns", no_thorns("without thorns")),
  C("Leaves spirally arranged", k("leaf_arrangement")),
  C("laminas penniveined", "leaf | venation"),
  C(
    "Inflorescences sessile cymes or fascicles, never repeatedly dichotomous",
    k("inflorescence_type", "Inflorescences sessile cymes or fascicles"),
    "inflorescence | branching"
  ),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C("homostylous", "style | description | heterostyly"),
  C("calyx cupular, shortly 3--6(--7)-dentate", "calyx | division"),
  C(
    "petals (5--)6(--7), not splitting, connate at base",
    n("flower_perianth_merism", "(5--)6(--7)"),
    petal_fusion("connate", "connate")
  ),
  C(
    "glabrous or rarely puberulous outside, hairy inside",
    "petals | indumentum"
  ),
  C(
    "stamens (5--)6(--7), epipetalous",
    n("flower_fertile_stamens_count", "(5--)6(--7)"),
    "stamens | arrangement | epipetalous"
  ),
  C(
    "filaments flat, glabrous at base, hairy at apex",
    "filaments | indumentum"
  ),
  C(
    "connective thick, anthers minute, staminodes none",
    "anthers | description"
  ),
  C(
    "nectary disc concave below, with a keel above, 6-dentate, fleshy",
    "disc | description"
  ),
  C("ovary half inferior", half_inferior),
  C(
    "base immersed into nectary disc, partially 2(--3)-locular at base",
    incomplete
  ),
  C("style short conical", style_shape("conical")),
  C("stigma shortly 2(--3)-lobed", stigma("2(--3)")),
  C("placentation free-central", free_central),
  C(
    "calyx not enlarging nor splitting in the fruit; nectary disc persistent, enlarging and surrounding the drupe; style persistent",
    "fruit | description | calyx, disc and style in fruit"
  ),
  C(
    "pericarp thin and fleshy, smooth or tuberculate when mature",
    k("fruit_fleshiness"),
    k("fruit_surface_texture")
  ),
  C("endocarp thin, crustaceous", "fruit | texture | endocarp"),
  C("endosperm copious, starchy and oily", "seed | description | endosperm")
)

anacolosa_frutescens <- taxon(
  "Anacolosa frutescens",
  "species",
  region = PM,
  P(301),
  C(
    "Small tree to 15 m tall (in Borneo to 30 m)",
    k("plant_growth_form"),
    v("plant_height", "to 15 m"),
    "plant | size | height in Borneo, outside the region"
  ),
  C(
    "Bole straight or crooked, to 20 cm diameter",
    v("plant_diameter_breast_height", "to 20 cm"),
    "bole | shape"
  ),
  C("buttresses none", "bole | presence | buttresses"),
  C(
    "Bark grey to brown, smooth or with horizontal rings or lenticellate",
    k("bark_colour"),
    k("bark_texture"),
    "bark | surface | rings and lenticels"
  ),
  C(
    "inner bark brown to deep red, soft, fibrous; cambium pink; sap none",
    "inner bark | colour"
  ),
  C(
    "sapwood pale brown, yellowish brown or white, hard",
    "sapwood | colour"
  ),
  C(
    "Crown monopodial, deep and broadly pyramidal, bushy",
    k("stem_branching_form"),
    k("plant_canopy_form"),
    "crown | shape | deep, bushy"
  ),
  C(
    "Twigs whitish brown, 2--6 mm diameter, lenticellate",
    "twigs | colour",
    "twigs | size"
  ),
  C("young twigs straight, smooth", "twigs | shape"),
  C(
    "petioles slender, becoming stout with age, 3--15 mm long, 1--3 mm diameter, not thickened",
    v("petiole_length", "3--15 mm"),
    v("petiole_width", "1--3 mm"),
    "petiole | shape"
  ),
  P(303),
  C(
    "laminas elliptic to ovate, occasionally obovate",
    k("leaf_shape")
  ),
  C(
    "(1.5--)6--17.5(--22) x (0.6--)2.5--7(--10) cm",
    lw("leaf", "(1.5--)6--17.5(--22) x (0.6--)2.5--7(--10) cm")
  ),
  C(
    "coriaceous and glossy when fresh",
    k("leaf_constitution"),
    k("leaf_surface_reflectivity")
  ),
  C(
    "chartaceous or occasionally coriaceous when dried",
    "leaf | texture | dried state"
  ),
  C(
    "finely tuberculate above (more so beneath)",
    "leaf | surface | tuberculate"
  ),
  C("base narrowed, rarely rounded", k("leaf_base_shape"), narrowed),
  C("margin entire", k("leaf_margin")),
  C("apex acuminate or acute", k("leaf_apex_shape")),
  C("acumen 3--12 mm long", "leaf | size | acumen"),
  C(
    "midrib flat or slightly sunken above, prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins 4--7 pairs, occasionally drying crinkly, flat above, prominent beneath, looping near margin",
    veins
  ),
  C(
    "tertiary veins reticulate, conspicuous on both surfaces",
    "leaf | venation | tertiary veins"
  ),
  C(
    "Inflorescences sessile cymes",
    k("inflorescence_type")
  ),
  C(
    "on small woody bracteolate axes",
    "inflorescence | description | axis"
  ),
  C("bracts and bracteoles caducous", "bracts | persistence"),
  C(
    "Flowers in clusters of (2--)5--15 per fascicle",
    "inflorescence | count | flowers per fascicle"
  ),
  C("white, green or greenish white", k("flower_colour")),
  C(
    "pedicels filiform, 2--5 mm long, sparsely puberulous",
    v("pedicel_length", "2--5 mm"),
    "pedicel | indumentum"
  ),
  C("buds whitish green", "flower bud | colour"),
  C(
    "calyx cupular, shortly 6-dentate, 1--1.5 mm long, 1.5--2 mm diameter, sparsely puberulous",
    "calyx | size",
    "calyx | division"
  ),
  C("petals 6", n("flower_perianth_merism", "6")),
  C(
    "lanceolate to ovate, inside lower part concave, upper part recurved",
    petal_shape("lanceolate ovate", "lanceolate ovate")
  ),
  C("c. 3 x 2 mm", lw("flower_petal", "c. 3 x 2 mm")),
  C(
    "thick and fleshy, glabrous outside, hairy inside at the base of recurving part",
    "petals | indumentum"
  ),
  C("stamens 6--7", n("flower_fertile_stamens_count", "6--7")),
  C("filaments to 1 mm long", v("flower_filament_length", "to 1 mm")),
  C(
    "anthers ovoid, c. 0.5 mm long, hairy on top",
    v("flower_anther_length", "c. 0.5 mm"),
    "anthers | indumentum"
  ),
  C(
    "nectary disc 12-grooved, 1--2 mm high, 2--3 mm diameter",
    "disc | description"
  ),
  C(
    "ovary base immersed into nectary disc, the exposed portion c. 2 mm tall, c. 1 mm diameter",
    "ovary | size | exposed part only"
  ),
  C(
    "style short conical, c. 2 mm long",
    v("flower_style_length", "c. 2 mm"),
    style_shape("conical")
  ),
  C("stigma shortly 2(--3)-lobed", stigma("2(--3)")),
  C(
    "stalk slender, 1--7(--10) mm long, 1--2 mm diameter",
    "fruit stalk | size"
  ),
  C(
    "drupes green ripening yellow, to orange, purple and finally red",
    drupe,
    k(
      "fruit_colour",
      "red",
      note = "Final ripe colour; ripening through yellow, orange and purple."
    )
  ),
  C("obovoid", k("fruit_shape")),
  C(
    "7--23 mm long, 5--15 mm diameter",
    v("fruit_length", "7--23 mm"),
    v("fruit_width", "5--15 mm")
  ),
  C("smooth when mature", k("fruit_surface_texture")),
  C(
    "apex truncate or minutely emarginated; style base persistent",
    "fruit | shape | apex"
  ),
  C("Seed ovoid or globose", k("seed_shape")),
  C(
    "4--19 mm long, 3--12 mm diameter",
    v("seed_length", "4--19 mm"),
    v("seed_width", "3--12 mm")
  )
)

erythropalum_scandens <- taxon(
  "Erythropalum scandens",
  "species",
  region = PM,
  P(304),
  C(
    "Slender climbing shrubs or lianas, to 10 m tall",
    k(
      "plant_growth_form",
      "climbing shrubs lianas",
      "shrub climber_woody"
    ),
    v("plant_height_climbing_plant", "to 10 m")
  ),
  C("without a strong garlic smell", garlic),
  C("thorns none", no_thorns("thorns none")),
  C(
    "Stems whitish brown or green to brownish green, 2--10 mm diameter, slender, occasionally branched, lenticellate",
    "stem | size | diameter of climbing stems",
    "stem | colour"
  ),
  C("young twigs straight", "twigs | shape"),
  C(
    "Tendrils axillary, simple, 1--3 mm diameter, becoming woody, thickened distally, narrowed again at tip, glabrous, smooth or lenticellate",
    k("plant_climbing_mechanism"),
    "tendrils | description"
  ),
  C(
    "Leaves spirally arranged or sub-distichous",
    k("leaf_arrangement")
  ),
  C("3(--5)-pliveined", "leaf | venation"),
  C(
    "petioles long, slender, 8--40(--48) mm long, 1--2 mm diameter, slightly thickened and turning blackish brown at both ends",
    v("petiole_length", "8--40(--48) mm"),
    v("petiole_width", "1--2 mm"),
    slender,
    "petiole | shape | thickened at both ends"
  ),
  C(
    "laminas ovate to broadly ovate, occasionally oblong",
    k("leaf_shape")
  ),
  C(
    "6.5--18.8 x 2.5--9(--12.7) cm",
    lw("leaf", "6.5--18.8 x 2.5--9(--12.7) cm")
  ),
  C("chartaceous", k("leaf_constitution")),
  C("smooth on both surfaces", "leaf | surface | smooth"),
  C("base shortly cordate or truncate", k("leaf_base_shape")),
  C("margin entire", k("leaf_margin")),
  C("apex acuminate", k("leaf_apex_shape")),
  C("acumen 2--21 mm long", "leaf | size | acumen"),
  C(
    "midrib flat above, prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "basal veins 1 or 2 pairs, long and upwardly extending to about one-third of lamina length, rarely up to halfway",
    "basal veins | count"
  ),
  C(
    "lateral veins 3--6 pairs, occasionally drying crinkly, flat above, slightly prominent beneath, obscure near margin",
    veins
  ),
  C(
    "tertiary veins reticulate, conspicuous or slightly inconspicuous on both surfaces",
    "leaf | venation | tertiary veins"
  ),
  C(
    "Inflorescences cymose, repeatedly dichotomous, slender, 3.6--13(--19) cm long",
    k("inflorescence_type"),
    v("inflorescence_length", "3.6--13(--19) cm"),
    "inflorescence | branching"
  ),
  C(
    "peduncles 2.7--7.6 cm long",
    v("inflorescence_peduncle_length", "2.7--7.6 cm")
  ),
  C(
    "rachis 0.9--13.8 cm long",
    v("inflorescence_length", "0.9--13.8 cm", em = "inflorescence rachis")
  ),
  C("bracts caducous", "bracts | persistence"),
  C(
    "bracteoles triangular, minute, to 1 x 1 mm, usually caducous",
    bracteole("to 1 x 1 mm"),
    "bracteoles | shape"
  ),
  C(
    "bracteoles lanceolate, to 1 x 1 mm, usually caducous",
    "bracteoles | size | second 'bracteoles' clause, probably a repeat"
  ),
  C(
    "Flowers bisexual or androdioecious",
    k("flower_structural_sex_type"),
    k("sex_type")
  ),
  C("homostylous", "style | description | heterostyly"),
  C(
    "yellow to yellowish white, rarely red",
    k("flower_colour")
  ),
  C(
    "pedicels filiform, 2--7(--10) mm long, glabrous",
    v("pedicel_length", "2--7(--10) mm"),
    "pedicel | indumentum"
  ),
  C(
    "calyx cupular, shortly 4- or 5-lobed, 1--2 mm long, c. 1 mm diameter, glabrous",
    "calyx | size",
    "calyx | division"
  ),
  C(
    "petals 5, ovate, c. 2 x 2 mm, thin, not splitting, connate at base, apex incurved",
    n("flower_perianth_merism", "5"),
    lw("flower_petal", "c. 2 x 2 mm"),
    petal_shape("ovate", "ovate"),
    petal_fusion("connate", "connate")
  ),
  P(306),
  C(
    "glabrous outside, margin of basal half with a hairy tuft inside",
    "petals | indumentum"
  ),
  C(
    "stamens 5, epipetalous",
    n("flower_fertile_stamens_count", "5"),
    "stamens | arrangement | epipetalous"
  ),
  C(
    "filaments terete, to 1 mm long, glabrous",
    v("flower_filament_length", "to 1 mm"),
    "filaments | shape"
  ),
  C(
    "connective thick, anthers cordate, c. 0.5 mm long, glabrous",
    v("flower_anther_length", "c. 0.5 mm"),
    "anthers | shape"
  ),
  C("staminodes none", "staminodes | presence"),
  C(
    "nectary disc cupular, fleshy, yellow, 5-crenate, c. 1 mm high, c. 2 mm diameter",
    "disc | description"
  ),
  C(
    "ovary inferior",
    k("flower_ovary_position", "inferior", "inferior")
  ),
  C("partially 2(--3)-locular at base", incomplete),
  C(
    "conical, to 2 x 1 mm",
    ovary_size("to 2 x 1 mm"),
    "ovary | shape"
  ),
  C(
    "surrounded by the fleshy flat nectary disc",
    "disc | description"
  ),
  C(
    "style short, conical, less than 0.5 mm long",
    v("flower_style_length", "less than 0.5 mm"),
    style_shape("conical")
  ),
  C("stigma minutely 3-lobed", stigma("3")),
  C(
    "ovules 2 or 3 per locule",
    "ovules | count | contradicts the family 'each locule with a single ovule'"
  ),
  C("placentation free-central", free_central),
  C(
    "stalk slender, thickened distally, 13--25 mm long, 1.5--2 mm diameter",
    "fruit stalk | size"
  ),
  C(
    "calyx yellow turning orange red to deep red, enlarging and covering the drupe almost entirely, splitting into 3--6 segments and recurved in the mature fruit",
    "calyx | colour | in fruit",
    "calyx | persistence | in fruit"
  ),
  C("nectary persistent but not enlarging", "disc | persistence"),
  C(
    "drupe ellipsoid or ovoid, narrowed towards base",
    drupe,
    k("fruit_shape")
  ),
  C(
    "15--25 mm long, 7--12 mm diameter",
    v("fruit_length", "15--25 mm"),
    v("fruit_width", "7--12 mm")
  ),
  C("apex rounded, style caducous", "fruit | shape | apex"),
  C(
    "pericarp thin and fleshy, smooth when mature",
    k("fruit_fleshiness"),
    k("fruit_surface_texture")
  ),
  C(
    "green ripening purple, deep blue, purplish black or bluish black",
    k(
      "fruit_colour",
      "purple deep blue purplish black bluish black",
      "purple blue black",
      note = "Ripe colour."
    )
  ),
  C("endocarp crustaceous to woody", "fruit | texture | endocarp"),
  C("Seeds ellipsoid or ovoid", k("seed_shape")),
  C(
    "10--21 mm long, 5--10 mm diameter",
    v("seed_length", "10--21 mm"),
    v("seed_width", "5--10 mm")
  ),
  C(
    "cut seed with an unpleasant smell; endosperm copious, oily",
    "seed | description | smell and endosperm"
  )
)

harmandia_mekongensis <- taxon(
  "Harmandia mekongensis",
  "species",
  region = PM,
  P(307),
  C(
    "Small to medium monoecious trees to 23 m tall (in Borneo to 30 m)",
    k("plant_growth_form"),
    k("sex_type"),
    v("plant_height", "to 23 m"),
    "plant | size | height in Borneo, outside the region"
  ),
  C("flowering at 6 m tall", "plant | size | height at first flowering"),
  C("without a strong garlic smell", garlic),
  C("without tendrils or thorns", no_thorns("without thorns")),
  C(
    "Bole straight or slightly forking, to 36 cm diameter",
    v("plant_diameter_breast_height", "to 36 cm"),
    "bole | shape"
  ),
  C("base fluted", k("stem_base_form")),
  C("buttresses none", "bole | presence | buttresses"),
  C(
    "Bark grey-brown, scaly",
    k("bark_colour", "grey brown"),
    "bark | texture | scaly has no level"
  ),
  C(
    "inner bark white or pale yellow, granular; sap none",
    "inner bark | colour"
  ),
  C("sapwood pale yellow to white", "sapwood | colour"),
  C(
    "Twigs drying black, slender, 1--4(--6) mm diameter, shallowly fissured, lenticellate",
    "twigs | size",
    "twigs | surface"
  ),
  C(
    "young twigs slender, distinctly zig-zag",
    "twigs | shape | zig-zag"
  ),
  C("Leaves alternate", k("leaf_phyllotaxis")),
  C(
    "petioles slender, 3--7(--9) mm long, 1--1.5 mm diameter, not thickened",
    v("petiole_length", "3--7(--9) mm"),
    v("petiole_width", "1--1.5 mm"),
    slender
  ),
  C(
    "laminas dark green above, pale green beneath",
    k("leaf_surface_colour", "dark green", em = upper),
    k("leaf_surface_colour", "pale green", em = lower)
  ),
  C("ovate, rarely elliptic", k("leaf_shape")),
  C("occasionally lanceolate when young", "leaf | shape | young leaves"),
  C("4--12.3 x 1.5--5 cm", lw("leaf", "4--12.3 x 1.5--5 cm")),
  C("coriaceous", k("leaf_constitution")),
  C(
    "finely tuberculate on both surfaces",
    "leaf | surface | tuberculate"
  ),
  C("base narrowed", narrowed),
  C("margin recurved and wavy", k("leaf_margin_posture")),
  C("apex acuminate", k("leaf_apex_shape")),
  C("acumen 2--11 mm long", "leaf | size | acumen"),
  C("venation pinnate", "leaf | venation"),
  C(
    "midrib flat above, prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins 5--8 pairs, often obscure on both surfaces",
    veins
  ),
  C(
    "tertiary veins reticulate, often obscure on both surfaces",
    "leaf | venation | tertiary veins"
  ),
  C(
    "Inflorescences in short racemes, never repeatedly dichotomous, 1--1.5 cm long, c. 5-flowered",
    k("inflorescence_type", "racemes"),
    v("inflorescence_length", "1--1.5 cm"),
    n("flowers_per_inflorescence", "c. 5"),
    "inflorescence | branching"
  ),
  C("bracts caducous", "bracts | persistence"),
  C(
    "bracteoles triangular, minute, to 0.5 x 0.5 mm, caducous",
    bracteole("to 0.5 x 0.5 mm"),
    "bracteoles | shape"
  ),
  C(
    "Flowers unisexual, homostylous; pedicels filiform, 0.5--1 mm long, glabrous; calyx green, cupular, c. 0.5 mm long, c. 2 mm diameter, very shortly 4-dentate, glabrous; petals green, not splitting, connate at base and forming a fleshy, glabrous urceolate tube, c. 1.5 mm long, c. 2 mm diameter; nectary disc rounded, crenulate, thin, c. 1 mm diameter, inconspicuous in fruit (Laos, Harmand 1322)",
    paste("flower | description |", laos)
  ),
  C(
    "Male flowers: petals 4; stamens 4, epipetalous, filaments glabrous, 1--1.5 mm long, connate into a tube with free anthers on top, connective thick, anthers cordate, c. 0.5 mm long (Laos, Harmand 1322); ovary rudimentary",
    paste("male flower | description |", laos)
  ),
  C(
    "Female flowers: petals 6--8; staminodial tube without anthers; ovary superior, conical, c. 1 mm long, completely 1-locular, style shortly conical, c. 0.5 mm long, stigma shortly 3-lobed (Laos, Harmand 1322), c. 0.5 mm long, ovules 2",
    paste("female flower | description |", laos)
  ),
  C(
    "stalk slender, becoming stout with age, (14--)20--30 mm long, 2--4 mm diameter",
    "fruit stalk | size"
  ),
  C(
    "calyx pink, fleshy and much enlarged, not splitting when mature, apex recurved to form an orbicular and spreading skirt, (3.4--)4.4--11.5 cm diameter, adnate to fruit at the base for c. 1 cm long",
    "calyx | colour | in fruit",
    "calyx | size | in fruit"
  ),
  P(309),
  C(
    "drupe obovoid to ellipsoid, narrowed towards base",
    drupe,
    k("fruit_shape")
  ),
  C(
    "10--43 mm long, 10--25 mm diameter",
    v("fruit_length", "10--43 mm"),
    v("fruit_width", "10--25 mm")
  ),
  C("apex rounded, style caducous", "fruit | shape | apex"),
  C(
    "pericarp fleshy, smooth when mature",
    k("fruit_fleshiness"),
    k("fruit_surface_texture")
  ),
  C(
    "glaucous green turning to purple-black with a waxy bloom when dry",
    k(
      "fruit_colour",
      "glaucous green",
      "green",
      note = "Fresh colour; purple-black is the dried state."
    ),
    "fruit | colour | dried state"
  ),
  C("endocarp thin, woody", "fruit | texture | endocarp"),
  C(
    "Seed oblong to ellipsoid",
    k("seed_shape"),
    "seed | shape | oblong has no level"
  ),
  C(
    "7--35 mm long, 7--18 mm diameter",
    v("seed_length", "7--35 mm"),
    v("seed_width", "7--18 mm")
  ),
  C("endosperm oily", "seed | description | endosperm")
)

ochanostachys_amentacea <- taxon(
  "Ochanostachys amentacea",
  "species",
  region = PM,
  P(310),
  C(
    "Small to very big tree to 50 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 50 m")
  ),
  C("flowering at 5 m tall", "plant | size | height at first flowering"),
  C("without a strong garlic smell", garlic),
  C("without tendrils or thorns", no_thorns("without thorns")),
  C(
    "Bole straight or fluted, to 80 cm diameter",
    k("stem_base_form"),
    v("plant_diameter_breast_height", "to 80 cm"),
    "bole | shape"
  ),
  C(
    "usually with short buttresses, to 46 cm tall, 10 cm thick",
    k("stem_base_form", "buttresses", q = "usually"),
    "bole | size | buttresses"
  ),
  C(
    "Bark shedding off into thin, irregular scales, exposing pale brown patches with a purplish tinge, giving a dippled appearance, or smooth",
    k("bark_texture", "smooth"),
    "bark | texture | shedding in scales, dippled"
  ),
  C(
    "inner bark yellowish to orange brown, soft, firmly fibrous",
    "inner bark | colour"
  ),
  C(
    "latex milky white, in tiny droplets, sticky and slow appearing",
    "inner bark | presence | latex"
  ),
  C("sapwood brownish yellow, hard", "sapwood | colour"),
  C(
    "Crown dense, conical, silvery with drooping leaves",
    k("plant_canopy_form"),
    "crown | shape | conical has no level",
    "crown | colour"
  ),
  C(
    "Twigs to 10 mm diameter, flaky, rough or lenticellate",
    "twigs | size",
    "twigs | surface"
  ),
  C(
    "young twigs 2--6 mm diameter, straight, smooth",
    "twigs | size"
  ),
  C("Leaves spirally arranged", k("leaf_arrangement")),
  C(
    "petioles slender, (7--) 10--25(--35) mm long, 1--2(--3) mm diameter, thickened and darker towards apex",
    v("petiole_length", "(7--)10--25(--35) mm"),
    v("petiole_width", "1--2(--3) mm"),
    slender,
    "petiole | shape | thickened towards apex"
  ),
  C(
    "laminas dark green and glossy above, light green beneath",
    k("leaf_surface_colour", "dark green", em = upper),
    k("leaf_surface_colour", "light green", "pale_green", em = lower),
    k("leaf_surface_reflectivity", "glossy above", em = upper)
  ),
  C(
    "elliptic or broadly elliptic, occasionally ovate, broadly ovate or obovate",
    k("leaf_shape")
  ),
  C(
    "(3.5--)6--18.5(--22) x (2.2--)3.2--8.5(--10) cm",
    lw("leaf", "(3.5--)6--18.5(--22) x (2.2--)3.2--8.5(--10) cm")
  ),
  C("subcoriaceous or chartaceous", k("leaf_constitution")),
  C(
    "finely tuberculate and with blackish dots on both surfaces",
    "leaf | surface | tuberculate, dots"
  ),
  C("base narrowed or rounded", k("leaf_base_shape"), narrowed),
  C("margin entire", k("leaf_margin")),
  C("apex acuminate", k("leaf_apex_shape")),
  C("acumen (2--)3--17(--30) mm long", "leaf | size | acumen"),
  C("venation pinnate", "leaf | venation"),
  C(
    "midrib sunken or flat above, prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins (3--)4--7 pairs, flat above, prominent beneath, obscure near margin",
    veins
  ),
  C(
    "tertiary veins scalariform, flat above, prominent beneath",
    "leaf | venation | tertiary veins"
  ),
  C(
    "Inflorescences racemes or spikes, simple, occasionally branched, never repeatedly dichotomous, (1.8--)3--12.4 cm long",
    k("inflorescence_type", "Inflorescences racemes or spikes"),
    v("inflorescence_length", "(1.8--)3--12.4 cm"),
    "inflorescence | branching"
  ),
  C("bracts caducous", "bracts | persistence"),
  C(
    "bracteoles small, ovate, to c. 1 x 1 mm",
    bracteole("to 1 x 1 mm"),
    "bracteoles | shape"
  ),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C("homostylous", "style | description | heterostyly"),
  C(
    "in opposite well-spaced clusters",
    "inflorescence | arrangement | flower clusters"
  ),
  C(
    "subsessile or with filiform and puberulous pedicels to 1 mm long",
    v(
      "pedicel_length",
      "to 1 mm",
      note = "Flowers 'subsessile or with' pedicels to this length."
    ),
    "pedicel | indumentum"
  ),
  C(
    "calyx green, cupular, 1--1.5 mm long, c. 2 mm diameter, shortly 4- or 5-dentate, puberulous, margin minutely ciliate",
    "calyx | colour",
    "calyx | size",
    "calyx | division"
  ),
  C(
    "petals white, greenish white or green, rarely yellow",
    k("flower_colour")
  ),
  C("(3--)4(--5)", n("flower_perianth_merism", "(3--)4(--5)")),
  C(
    "ovate or elliptic, 2--3 x 1--1.5 mm, not splitting, slightly connate at base",
    lw("flower_petal", "2--3 x 1--1.5 mm"),
    petal_shape("ovate elliptic", "ovate elliptical"),
    petal_fusion("connate", "connate")
  ),
  C(
    "glabrous outside, scarcely hairy inside, margin minutely ciliate",
    "petals | indumentum"
  ),
  C(
    "stamens 12--15 with 2--3 per petal, epipetalous",
    n("flower_fertile_stamens_count", "12--15"),
    "stamens | arrangement | epipetalous"
  ),
  C(
    "filaments flat, narrowed towards tip, to 2 mm long, glabrous",
    v("flower_filament_length", "to 2 mm"),
    "filaments | shape"
  ),
  C(
    "connective none, anthers light brown, c. 0.5 mm long",
    v("flower_anther_length", "c. 0.5 mm"),
    k("flower_anther_colour", "light brown", "brown")
  ),
  C("staminodes none", "staminodes | presence"),
  C(
    "nectary disc flat, c. 2 mm diameter, fleshy, inconspicuous (hardly visible in the fruit)",
    "disc | description"
  ),
  C("ovary superior", k("flower_ovary_position")),
  C("partially (2--)3(--4)-locular at base", incomplete),
  C(
    "broadly conical, vertically striate, c. 2 x 2 mm",
    ovary_size("c. 2 x 2 mm"),
    "ovary | shape"
  ),
  C("style short terete", style_shape("terete")),
  C("stigma minutely 3-lobed", stigma("3")),
  C("ovule 1 per locule", ovule_1),
  C("placentation basal", basal),
  C(
    "Fruit pendulous on a slender stalk; stalk (1.5--) 2--3(--8) mm long, 2--3 mm diameter",
    "fruit stalk | size",
    "fruit | arrangement | pendulous"
  ),
  C(
    "drupe green ripening yellow",
    drupe,
    k("fruit_colour", "yellow", note = "Ripe colour.")
  ),
  C("ellipsoid to obovoid, narrowed at base", k("fruit_shape")),
  C(
    "15--33 mm long, 13--30 mm diameter",
    v("fruit_length", "15--33 mm"),
    v("fruit_width", "13--30 mm")
  ),
  C(
    "often tuberculate, occasionally with white creamy sap",
    k("fruit_surface_texture", "often tuberculate"),
    "fruit | description | sap"
  ),
  C("apex rounded, style caducous", "fruit | shape | apex"),
  C(
    "pericarp thin, often tuberculate when mature",
    k("fruit_surface_texture", "often tuberculate"),
    "fruit | size | pericarp"
  ),
  C("endocarp woody", "fruit | texture | endocarp"),
  C(
    "calyx not enlarging, nor splitting when mature",
    "calyx | persistence | in fruit"
  ),
  C("Seed globose or subglobose", k("seed_shape")),
  C(
    "10--27.5 mm long, 10--27 mm diameter",
    v("seed_length", "10--27.5 mm"),
    v("seed_width", "10--27 mm")
  ),
  C(
    "endosperm starchy, with few oily droplets",
    "seed | description | endosperm"
  ),
  S("Note"),
  P(312),
  C(
    "It flowers and fruits throughout the year",
    k("flowering_time", strrep("y", 12), strrep("y", 12)),
    k("fruiting_time", strrep("y", 12), strrep("y", 12))
  )
)

olax <- taxon(
  "Olax",
  "genus",
  P(312),
  C(
    "Trees or climbing shrubs",
    k(
      "plant_growth_form",
      "trees climbing shrubs",
      "tree shrub climber"
    )
  ),
  C("without a strong garlic smell", garlic),
  C(
    "thorns occasionally present, but not from the axils",
    thorn("thorns", "occasionally")
  ),
  C("tendrils none", "plant | presence | tendrils"),
  C(
    "Leaves spirally arranged, sometimes distichous",
    k("leaf_arrangement")
  ),
  C("laminas penniveined", "leaf | venation"),
  C(
    "racemes, panicles or spikes, never repeatedly dichotomous, or flowers rarely solitary",
    k("inflorescence_type"),
    "inflorescence | branching"
  ),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C("homo- or hetero-stylous", "style | description | heterostyly"),
  C("calyx cupular, obscurely 4--5-dentate", "calyx | division"),
  P(313),
  C(
    "petals 3, entirely or distal half splitting and appearing to be 6 (rarely 5), free or connate in pairs",
    n("flower_perianth_merism", "3"),
    petal_fusion("free connate", "free connate"),
    "petals | division | splitting"
  ),
  C("puberulous outside, glabrous inside", "petals | indumentum"),
  C(
    "stamens 8, epipetalous",
    "stamens | count | fertile stamens and staminodes together"
  ),
  C("fertile stamens 3", n("flower_fertile_stamens_count", "3")),
  C(
    "filaments flat or terete, glabrous, connective none, anthers minute",
    "filaments | shape"
  ),
  C(
    "staminodes 5, filaments terete, narrowed towards tip, glabrous",
    "staminodes | description"
  ),
  C(
    "nectary disc concave, 4--5-dentate, fleshy",
    "disc | description"
  ),
  C("ovary superior", k("flower_ovary_position")),
  C(
    "completely 1-locular or partially 3-locular at base",
    incomplete
  ),
  C("style terete", style_shape("terete")),
  C("stigma shortly 3-lobed", stigma("3")),
  C("placentation free-central", free_central),
  C(
    "calyx enlarging, becoming cup-shaped or almost entirely covering the fruit, not splitting when mature; nectary disc persistent, not enlarging; style persistent",
    "fruit | description | calyx, disc and style in fruit"
  ),
  C(
    "pericarp thin, spongy, smooth or tuberculate when mature",
    k("fruit_surface_texture"),
    "fruit | texture | pericarp spongy"
  ),
  C("endocarp stony", "fruit | texture | endocarp"),
  C("endosperm oily", "seed | description | endosperm")
)

olax_imbricata <- taxon(
  "Olax imbricata",
  "species",
  region = PM,
  P(313),
  C(
    "Climbing shrub without thorns",
    k("plant_growth_form", "climbing shrub", "shrub climber"),
    no_thorns()
  ),
  C("Bark finely lenticellate", "bark | surface | lenticels"),
  C(
    "Twigs to 8 mm diameter, shallowly fissured, lenticellate, glabrescent",
    "twigs | size",
    "twigs | indumentum | glabrescent"
  ),
  C(
    "young twigs straight, smooth, sparsely red pubescent",
    "twigs | indumentum | young twigs only"
  ),
  C(
    "petioles slender, 3--8 mm long, 1.5--2(--3) mm diameter, glabrous, not thickened, shallowly grooved above when old",
    v("petiole_length", "3--8 mm"),
    v("petiole_width", "1.5--2(--3) mm"),
    slender,
    "petiole | surface"
  ),
  C("laminas ovate or elliptic", k("leaf_shape")),
  C("6.1--16 x 2.6--5.4 cm", lw("leaf", "6.1--16 x 2.6--5.4 cm")),
  C("coriaceous", k("leaf_constitution")),
  C("glossy above", k("leaf_surface_reflectivity", em = upper)),
  C("base rounded or cuneate", k("leaf_base_shape")),
  C("margin entire", k("leaf_margin")),
  C("apex acute or shortly acuminate", k("leaf_apex_shape")),
  C("acumen 2--5(--10) mm long", "leaf | size | acumen"),
  C(
    "midrib sunken or flat above, prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins 6--9 pairs, flat above, prominent beneath",
    veins
  ),
  C(
    "tertiary veins slightly inconspicuous",
    "leaf | venation | tertiary veins"
  ),
  C(
    "Inflorescences racemes, (5--)10--15 mm long, usually branched, many-flowered, sparsely pubescent",
    k("inflorescence_type", "racemes"),
    v("inflorescence_length", "(5--)10--15 mm"),
    "inflorescence | branching",
    "inflorescence | count | many-flowered",
    "inflorescence | indumentum"
  ),
  C("bracts caducous", "bracts | persistence"),
  P(314),
  C(
    "bracteoles ovate, concave, c. 1 x 1 mm, margin ciliate, apex truncate",
    bracteole("c. 1 x 1 mm"),
    "bracteoles | shape"
  ),
  C("Flowers homostylous", "style | description | heterostyly"),
  C(
    "pedicels filiform, 1--2 mm long",
    v("pedicel_length", "1--2 mm")
  ),
  C(
    "calyx cupular, obscurely 4- or 5-dentate, c. 2 mm long, 1--2 mm diameter, puberulous",
    "calyx | size",
    "calyx | division"
  ),
  C(
    "petals 3, splitting entirely and appearing to be 5 or 6, white",
    n("flower_perianth_merism", "3"),
    k("flower_colour"),
    "petals | division | splitting"
  ),
  C(
    "oblong, 6--12 x c. 2 mm, sparsely hairy inside",
    lw("flower_petal", "6--12 x c. 2 mm"),
    petal_shape("oblong", "oblong"),
    "petals | indumentum"
  ),
  C("fertile stamens 3", n("flower_fertile_stamens_count", "3")),
  C(
    "filaments flat, 2--3 mm long, not entirely adnate to the petals",
    v("flower_filament_length", "2--3 mm"),
    filament_fusion("adnate", "adnate")
  ),
  C(
    "anthers oblong, c. 2 mm long, glabrous",
    v("flower_anther_length", "c. 2 mm"),
    "anthers | shape"
  ),
  C(
    "staminodes 5, filament terete, narrowed towards tip, c. 6--8 mm long, glabrous",
    "staminodes | description"
  ),
  C(
    "nectary disc concave, 4- or 5-dentate, minute, inconspicuous",
    "disc | description"
  ),
  C(
    "ovary bottle-shaped, c. 2 x 2 mm",
    ovary_size("c. 2 x 2 mm"),
    "ovary | shape"
  ),
  C(
    "style terete, c. 3 mm long",
    v("flower_style_length", "c. 3 mm"),
    style_shape("terete")
  ),
  C("stigma shortly 3-lobed", stigma("3")),
  C("ovules 3", "ovules | count"),
  C(
    "stalk slender, 1--2 mm long, c. 1 mm diameter",
    "fruit stalk | size"
  ),
  C(
    "calyx orange, ovate or elliptic, enlarging and almost entirely covering the fruit, apex rounded",
    "calyx | colour | in fruit",
    "calyx | persistence | in fruit"
  ),
  C(
    "drupe brown, ovoid or ellipsoid",
    drupe,
    k(
      "fruit_colour",
      note = "Only colour printed; ripeness not stated."
    ),
    k("fruit_shape")
  ),
  C(
    "18--20 mm long, 11--15 mm diameter",
    v("fruit_length", "18--20 mm"),
    v("fruit_width", "11--15 mm")
  ),
  C("apex rounded", "fruit | shape | apex"),
  C("Seed ovoid or ellipsoid", k("seed_shape")),
  C(
    "15--24 mm long, 13--20 mm diameter",
    v(
      "seed_length",
      "15--24 mm",
      note = "Seed size printed larger than the drupe (18--20 x 11--15 mm)."
    ),
    v(
      "seed_width",
      "13--20 mm",
      note = "Seed size printed larger than the drupe (18--20 x 11--15 mm)."
    )
  )
)

olax_scandens <- taxon(
  "Olax scandens",
  "species",
  region = PM,
  P(316),
  C(
    "Climbing shrub, hemiparasitic",
    k("plant_growth_form", "climbing shrub", "shrub climber"),
    k("parasitic", "hemiparasitic", "hemiparasitic")
  ),
  C(
    "scandent branches pendulous, often thorny, on old wood long and curved like a rhinoceros horn",
    thorn("thorny", "often"),
    "plant | arrangement | branches pendulous",
    "plant | armature | thorn shape"
  ),
  C(
    "Bark orange, shallowly fissured or finely lenticellate",
    k("bark_colour", "orange", "orange"),
    k("bark_texture"),
    "bark | surface | lenticels"
  ),
  C(
    "Twigs to 6 mm diameter, glabrous",
    k("stem_hairs"),
    "twigs | size"
  ),
  C("young twigs straight", "twigs | shape"),
  C(
    "Leaves almost distichous",
    "leaf | arrangement | 'almost distichous' not scored"
  ),
  C(
    "petioles slender, 4--12 mm long, 1--2 mm diameter, coppery puberulous, not thickened, when old not grooved above",
    v("petiole_length", "4--12 mm"),
    v("petiole_width", "1--2 mm"),
    slender,
    "petiole | indumentum"
  ),
  C(
    "laminas glossy green when fresh",
    k("leaf_surface_reflectivity"),
    k("leaf_surface_colour")
  ),
  C(
    "dark to yellowish green when dry",
    "leaf | colour | dried state"
  ),
  C("ovate or oblong", k("leaf_shape")),
  C(
    "(2.4--)3.7--18 x 1.8--7.5 cm",
    lw("leaf", "(2.4--)3.7--18 x 1.8--7.5 cm")
  ),
  C("chartaceous to thinly coriaceous", k("leaf_constitution")),
  C(
    "base rounded, occasionally narrowed",
    k("leaf_base_shape"),
    narrowed
  ),
  C("margin entire", k("leaf_margin")),
  C(
    "apex acute, occasionally shortly acuminate",
    k("leaf_apex_shape")
  ),
  C("acumen 3--15 mm long", "leaf | size | acumen"),
  C(
    "midrib flat above, prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins 5--8 pairs, flat above, prominent beneath",
    veins
  ),
  C(
    "tertiary veins inconspicuous",
    "leaf | venation | tertiary veins"
  ),
  C(
    "Inflorescences racemes, 6--17 mm long, puberulous",
    k("inflorescence_type"),
    v("inflorescence_length", "6--17 mm"),
    "inflorescence | indumentum"
  ),
  C("bracts caducous", "bracts | persistence"),
  C(
    "bracteoles ovate, concave, c. 1 x 1 mm, margin ciliate, apex truncate",
    bracteole("c. 1 x 1 mm"),
    "bracteoles | shape"
  ),
  C(
    "Flowers heterostylous, in clusters of 2 or 3",
    "style | description | heterostyly",
    "inflorescence | arrangement | flower clusters"
  ),
  C(
    "white, occasionally cream-yellow or yellow",
    k("flower_colour")
  ),
  C("fragrant", k("flower_scent_production")),
  C(
    "pedicels filiform, 1--2 mm long, puberulous",
    v("pedicel_length", "1--2 mm"),
    "pedicel | indumentum"
  ),
  C(
    "calyx cupular, minutely 4- or 5-dentate, to 1 mm long, 2 mm diameter, puberulous, apex truncate",
    "calyx | size",
    "calyx | division"
  ),
  C(
    "petals 3, splitting entirely or halfway, appearing to be 6",
    n("flower_perianth_merism", "3"),
    "petals | division | splitting"
  ),
  C(
    "oblong, 3--6(--7) x 1--2 mm",
    lw("flower_petal", "3--6(--7) x 1--2 mm"),
    petal_shape("oblong", "oblong")
  ),
  C(
    "puberulous outside, glabrous inside, apex incurved",
    "petals | indumentum"
  ),
  C(
    "stamens 8",
    "stamens | count | fertile stamens and staminodes together"
  ),
  C("fertile stamens 3", n("flower_fertile_stamens_count", "3")),
  C(
    "filaments terete, c. 2 mm long, entirely adnate to the petals",
    v("flower_filament_length", "c. 2 mm"),
    filament_fusion("adnate", "adnate")
  ),
  C(
    "anthers oblong, c. 2 mm long, glabrous",
    v("flower_anther_length", "c. 2 mm"),
    "anthers | shape"
  ),
  C(
    "staminodes 5, filaments terete, narrowed towards tip, c. 5 mm long",
    "staminodes | description"
  ),
  C(
    "ovary bottle-shaped, c. 1 x 1 mm",
    ovary_size("c. 1 x 1 mm"),
    "ovary | shape"
  ),
  C(
    "long styles 5--6.5 mm long, short styles 1.5--3 mm long",
    v("flower_style_length", "5--6.5 mm", em = "long-styled flower"),
    v("flower_style_length", "1.5--3 mm", em = "short-styled flower")
  ),
  C("stigma shortly 3-lobed", stigma("3")),
  C("ovules 3", "ovules | count"),
  C(
    "subsessile or with stout stalk to 3 mm long, 2 mm diameter",
    "fruit stalk | size"
  ),
  C(
    "calyx membranous, cup-shaped, covering about \u00be of the fruit, 5--10 mm long, 6--11 mm diameter, apex truncate",
    "calyx | size | in fruit"
  ),
  C(
    "drupes green turning orange or flesh-coloured to yellow",
    drupe,
    k("fruit_colour", "orange yellow", note = "Ripe colour."),
    "fruit | colour | flesh-coloured has no level"
  ),
  C("broadly ellipsoid or subglobose", k("fruit_shape")),
  C("smooth", k("fruit_surface_texture")),
  C(
    "7--12 mm long, 5--10 mm diameter",
    v("fruit_length", "7--12 mm"),
    v("fruit_width", "5--10 mm")
  ),
  C("apex rounded", "fruit | shape | apex"),
  C("Seed ellipsoid or subglobose", k("seed_shape")),
  C(
    "4--9 mm long, 3--7 mm diameter",
    v("seed_length", "4--9 mm"),
    v("seed_width", "3--7 mm")
  ),
  S("Note"),
  C(
    "root parasitism in the Peninsular Malaysian Olax scandens, which is non-host specific and infects even its own roots (autoparasitism)",
    k("parasitic", "root parasitism", "root_parasitic"),
    src = "Teo_1997"
  )
)

scorodocarpus_borneensis <- taxon(
  "Scorodocarpus borneensis",
  "species",
  region = PM,
  P(317),
  C(
    "Medium to very big tree to 55 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 55 m")
  ),
  C("all parts with a strong garlic smell", garlic),
  C("without tendrils or thorns", no_thorns("without thorns")),
  C(
    "Bole straight or crooked, to 122 cm diameter",
    v("plant_diameter_breast_height", "to 122 cm"),
    "bole | shape"
  ),
  C(
    "buttresses sometimes present, small, to 45 cm tall, 7 cm thick",
    k("stem_base_form", "buttresses sometimes present"),
    "bole | size | buttresses"
  ),
  C(
    "Bark light grey to red or brown, fissured or slightly scaly",
    k("bark_colour"),
    k("bark_texture"),
    "bark | texture | scaly has no level"
  ),
  C(
    "inner bark deep red or purplish red or brownish red to pink, mottled, soft, occasionally with yellow fibres; cambium yellow or white; sap none",
    "inner bark | colour"
  ),
  C(
    "sapwood pink, orange, yellowish brown or white, hard",
    "sapwood | colour"
  ),
  C(
    "Crown dense, rounded, small but occasionally big",
    k("plant_canopy_form", "dense rounded", "dense-crowned rounded"),
    "crown | size"
  ),
  C("Twigs to 10 mm diameter, rough", "twigs | size", "twigs | surface"),
  C(
    "young twigs straight, 2--6 mm diameter, smooth",
    "twigs | size"
  ),
  C("Leaves spirally arranged", k("leaf_arrangement")),
  C(
    "petioles slender, becoming stout with age, 10--21(--33) mm long, 1--3 mm diameter, distally weakly thickened",
    v("petiole_length", "10--21(--33) mm"),
    v("petiole_width", "1--3 mm"),
    "petiole | shape"
  ),
  C(
    "laminas elliptic to broadly elliptic, occasionally ovate or broadly ovate, rarely obovate",
    k("leaf_shape")
  ),
  C(
    "6.5--28.5 x 2.7--10.9 cm",
    lw("leaf", "6.5--28.5 x 2.7--10.9 cm")
  ),
  C("chartaceous to coriaceous", k("leaf_constitution")),
  C("smooth on both surfaces", "leaf | surface | smooth"),
  C("glossy above", k("leaf_surface_reflectivity", em = upper)),
  C("base narrowed or rounded", k("leaf_base_shape"), narrowed),
  C("margin entire", k("leaf_margin")),
  C("apex strongly acuminate", k("leaf_apex_shape")),
  C("acumen (2--)6--21 mm long", "leaf | size | acumen"),
  P(318),
  C("venation pinnate", "leaf | venation"),
  C(
    "midrib flat or sunken above, prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins 5--8 pairs, prominent on both surfaces (more so beneath)",
    veins
  ),
  C(
    "tertiary veins scalariform, slightly inconspicuous above, prominent beneath",
    "leaf | venation | tertiary veins"
  ),
  C(
    "short racemes, in clusters of 2 or 3 flowers, never repeatedly dichotomous, (0.7--)2--5 cm long, rusty to grey puberulous; bracts and bracteoles caducous, or flowers solitary",
    k("inflorescence_type", "racemes solitary"),
    v("inflorescence_length", "(0.7--)2--5 cm"),
    "inflorescence | arrangement | flower clusters",
    "inflorescence | indumentum",
    "bracts | persistence"
  ),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C("homostylous", "style | description | heterostyly"),
  C(
    "pedicels slender, 1--3 mm long, puberulous",
    v("pedicel_length", "1--3 mm"),
    "pedicel | indumentum"
  ),
  C(
    "calyx cupular, shortly 4--5-dentate, c. 1 mm long, 2--3 mm diameter, puberulous",
    "calyx | size",
    "calyx | division"
  ),
  C(
    "petals white, 4--5, not splitting, connate at the base",
    k("flower_colour"),
    n("flower_perianth_merism", "4--5"),
    petal_fusion("connate", "connate")
  ),
  C("glabrous outside, woolly inside", "petals | indumentum"),
  C(
    "narrowly oblong, 4--10 x 1--2 mm diameter, apex reflexed",
    lw("flower_petal", "4--10 x 1--2 mm"),
    petal_shape("oblong", "oblong")
  ),
  C(
    "stamens 8--10 with 2 per petal, epipetalous",
    n("flower_fertile_stamens_count", "8--10"),
    "stamens | arrangement | epipetalous"
  ),
  C(
    "filaments terete, to 1 mm long, glabrous, connective none",
    v("flower_filament_length", "to 1 mm"),
    "filaments | shape"
  ),
  C(
    "anthers yellow, oblong, 3--4 mm long",
    k("flower_anther_colour", "yellow", "yellow"),
    v("flower_anther_length", "3--4 mm"),
    "anthers | shape"
  ),
  C("staminodes none; nectary none", "disc | presence"),
  C("ovary superior", k("flower_ovary_position")),
  C("partially 3--4-locular at base", incomplete),
  C(
    "green, conical, c. 1 x 1 mm",
    ovary_size("c. 1 x 1 mm"),
    k("flower_ovary_colour", "green", "green"),
    "ovary | shape"
  ),
  C(
    "style white, 4--9 mm",
    k("flower_style_colour", "white", "white"),
    v("flower_style_length", "4--9 mm")
  ),
  C("stigma shortly 3--4-lobed", stigma("3--4")),
  C("ovule 1 per locule", ovule_1),
  C("placentation free-central", free_central),
  C(
    "stalk stout, 9--22 mm long, 5--8 mm diameter",
    "fruit stalk | size"
  ),
  C(
    "drupe obovoid, ellipsoid or globose",
    drupe,
    k("fruit_shape")
  ),
  C(
    "4--6.8 cm long, 4--5 cm diameter",
    v("fruit_length", "4--6.8 cm"),
    v("fruit_width", "4--5 cm")
  ),
  C("apex rounded, style caducous", "fruit | shape | apex"),
  C(
    "green or glaucous when young, occasionally with longitudinal brownish purple stripes",
    "fruit | colour | young fruit"
  ),
  C(
    "ripening brown",
    k("fruit_colour", note = "Ripe colour.")
  ),
  C(
    "calyx not enlarging, nor splitting when mature",
    "calyx | persistence | in fruit"
  ),
  C(
    "pericarp smooth, thin and fleshy, coarsely fibrous when mature",
    k("fruit_surface_texture"),
    k("fruit_fleshiness"),
    "fruit | texture | fibrous when mature"
  ),
  C("endocarp woody, smooth", "fruit | texture | endocarp"),
  C("Seed subglobose", k("seed_shape")),
  C(
    "1.6--5 cm long, 1.4--3 cm diameter",
    v("seed_length", "1.6--5 cm"),
    v("seed_width", "1.4--3 cm")
  ),
  C(
    "endosperm starchy, containing tannin",
    "seed | description | endosperm"
  )
)

strombosia <- taxon(
  "Strombosia",
  "genus",
  P(320),
  C("Trees or shrubs", k("plant_growth_form")),
  C("without a strong garlic smell", garlic),
  C("without tendrils or thorns", no_thorns("without thorns")),
  C("Leaves spirally arranged", k("leaf_arrangement")),
  C("laminas penniveined", "leaf | venation"),
  C(
    "Inflorescences in short cymes or fascicles, never repeatedly dichotomous, or flowers rarely solitary",
    k("inflorescence_type"),
    "inflorescence | arrangement | fascicle has no level"
  ),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C("homostylous", "style | description | heterostyly"),
  C(
    "calyx cupular, deeply or shortly 4--5-lobed",
    "calyx | division"
  ),
  C(
    "petals (4--)5, not splitting, free",
    n("flower_perianth_merism", "(4--)5"),
    petal_fusion("free", "free")
  ),
  C("glabrous outside, hairy inside", "petals | indumentum"),
  C(
    "stamens 5, epipetalous",
    n("flower_fertile_stamens_count", "5"),
    "stamens | arrangement | epipetalous"
  ),
  C(
    "filaments flat, hairy, connective none, anthers large, staminodes none",
    "filaments | indumentum"
  ),
  C(
    "nectary disc circular, (3--)5-dentate, fleshy",
    "disc | description"
  ),
  C(
    "ovary superior becoming half inferior by becoming immersed in the enlarged fleshy nectary disc",
    k(
      "flower_ovary_position",
      "superior becoming half inferior",
      "superior half_inferior",
      note = "Superior at first, half inferior as the disc enlarges."
    )
  ),
  C("partially 3--5-locular at base", incomplete),
  C("style short to filiform elongate", "style | shape"),
  C("stigma shortly 3--5(--6)-lobed", stigma("3--5(--6)")),
  C("placentation free-central", free_central),
  C(
    "calyx enlarging and adnate to the drupe, not splitting when mature; style persistent",
    drupe,
    "fruit | description | calyx and style in fruit"
  ),
  C("pericarp thin and fleshy", k("fruit_fleshiness")),
  C("endocarp crustaceous or woody", "fruit | texture | endocarp"),
  C("endosperm oily", "seed | description | endosperm")
)

strombosia_ceylanica <- taxon(
  "Strombosia ceylanica",
  "species",
  region = PM,
  P(321),
  C("Tree or shrub", k("plant_growth_form")),
  C("Bole straight", "bole | shape"),
  C(
    "Young twigs distinctly zig-zag",
    "twigs | shape | zig-zag"
  ),
  C("petioles not thickened", "petiole | shape"),
  C(
    "lamina base narrowed or rounded",
    k("leaf_base_shape"),
    narrowed
  ),
  C("margin entire", k("leaf_margin")),
  C("apex acuminate or acute", k("leaf_apex_shape")),
  C(
    "tertiary veins scalariform",
    "leaf | venation | tertiary veins"
  ),
  C("Inflorescences cymes, fascicles", k("inflorescence_type")),
  C("bracts and bracteoles caducous", "bracts | persistence"),
  C("pedicels filiform, glabrous", "pedicel | indumentum"),
  C(
    "calyx in (4--)5-deep-lobed, slightly connate at base, each lobe ovate, to 1 x 1 mm, margin minutely toothed",
    lw("flower_sepal", "to 1 x 1 mm", em = "calyx lobe"),
    "calyx | division"
  ),
  C("petals 5", n("flower_perianth_merism", "5")),
  C(
    "glabrous outside, hairy (except for base) inside",
    "petals | indumentum"
  ),
  C("stamens (4--)5", n("flower_fertile_stamens_count", "(4--)5")),
  C("nectary present", "disc | presence"),
  C("style terete, stigma minute", style_shape("terete")),
  C(
    "calyx enlarging and covering the drupe almost entirely",
    "calyx | persistence | in fruit"
  ),
  C(
    "drupe smooth, apex rounded",
    drupe,
    k("fruit_surface_texture"),
    "fruit | shape | apex"
  ),
  C("Seeds subglobose", k("seed_shape")),
  C(
    "c. 10 mm long, c. 11 mm diameter",
    v("seed_length", "c. 10 mm"),
    v("seed_width", "c. 11 mm")
  )
)

var_ceylanica <- taxon(
  "Strombosia ceylanica var. ceylanica",
  "variety",
  region = PM,
  P(321),
  C(
    "Usually small to medium tree (21 m tall), occasionally big tree to 36 m tall",
    k("plant_growth_form", "tree", "tree"),
    v("plant_height", "21 m", q = "usually"),
    v("plant_height", "to 36 m", q = "occasionally")
  ),
  C(
    "buttresses numerous, steep to equal, thin to thick",
    k("stem_base_form"),
    "bole | description | buttress form"
  ),
  C(
    "Bole occasionally slightly tapering at base, to 60 cm diameter",
    v("plant_diameter_breast_height", "to 60 cm"),
    "bole | shape"
  ),
  C(
    "Bark pinkish to purplish brown, finely scaly, peeling off in scroll-shaped patches or scales",
    k("bark_colour", "pinkish purplish brown", "pink brown"),
    "bark | texture | peeling in scrolls or scales"
  ),
  C(
    "inner bark cream with orange flecks, soft; cambium purple",
    "inner bark | colour"
  ),
  C("sapwood pale brown, hard", "sapwood | colour"),
  C(
    "Crown dense and spreading or thin with few small branches at top",
    k("plant_canopy_form", "dense and spreading"),
    "crown | description | alternative 'thin' has no level"
  ),
  C("Twigs lenticellate and tuberculate", "twigs | surface"),
  C(
    "petioles slender, 5--15(--19) mm long, 1--2(2.5) mm diameter",
    v("petiole_length", "5--15(--19) mm"),
    v(
      "petiole_width",
      "1--2(--2.5) mm",
      note = "Printed '1--2(2.5) mm', read as 1--2(--2.5) mm."
    ),
    slender
  ),
  P(322),
  C("laminas ovate or elliptic", k("leaf_shape")),
  C("5--16(--19) x 2.4--8 cm", lw("leaf", "5--16(--19) x 2.4--8 cm")),
  C(
    "thickly coriaceous, rarely thinly coriaceous",
    k("leaf_constitution")
  ),
  C(
    "tuberculate both surfaces (more so beneath)",
    "leaf | surface | tuberculate"
  ),
  C("apex acuminate or acute", k("leaf_apex_shape")),
  C("acumen 2--10(--15) mm long", "leaf | size | acumen"),
  C(
    "midrib flat above, prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins 5--8 pairs, obscure above, conspicuous beneath",
    veins
  ),
  C(
    "tertiary veins slightly obscure above, prominent beneath",
    "leaf | venation | tertiary veins"
  ),
  C(
    "Inflorescences in fascicles of 2--4 flowers or flowers solitary",
    "inflorescence | arrangement | fascicle or solitary; fascicle has no level"
  ),
  C(
    "peduncles 3--7 mm long",
    v("inflorescence_peduncle_length", "3--7 mm")
  ),
  C(
    "Flowers white or cream, occasionally green",
    k("flower_colour")
  ),
  C("pedicels 0.5--2.5 mm long", v("pedicel_length", "0.5--2.5 mm")),
  C("calyx in (4--)5-deep-lobed", "calyx | division"),
  C(
    "petals oblong, 3--5 x c. 1 mm",
    lw("flower_petal", "3--5 x c. 1 mm"),
    petal_shape("oblong", "oblong")
  ),
  C("stamens (4--)5", n("flower_fertile_stamens_count", "(4--)5")),
  C(
    "filaments flat, to 1 mm long, hairy",
    v("flower_filament_length", "to 1 mm"),
    "filaments | indumentum"
  ),
  C(
    "anthers ovate, c. 1 mm long",
    v("flower_anther_length", "c. 1 mm"),
    "anthers | shape"
  ),
  C(
    "nectary disc shallowly 5-crenate, c. 1 mm tall, c. 2 mm diameter",
    "disc | description"
  ),
  C(
    "ovary base immersed in the enlarged nectary disc, the exposed portion c. 2 x 2 mm",
    "ovary | size | exposed part only"
  ),
  C("style 1--3.5 mm long", v("flower_style_length", "1--3.5 mm")),
  C("ovule 1 per locule", ovule_1),
  C(
    "stalks stout, to 10 mm long, 2--4 mm diameter",
    "fruit stalk | size"
  ),
  C(
    "drupe green (in Borneo pink to purple)",
    drupe,
    k(
      "fruit_colour",
      "green",
      note = "Only colour printed for Peninsular Malaysia; ripeness not stated."
    ),
    "fruit | colour | in Borneo, outside the region"
  ),
  C("ovoid, ellipsoid or obovoid", k("fruit_shape")),
  C(
    "7--22 mm long, 1--19 mm diameter",
    v("fruit_length", "7--22 mm"),
    v("fruit_width", "1--19 mm")
  ),
  C("style persistent, tiny", "style | persistence"),
  C("Seeds subglobose", k("seed_shape")),
  C(
    "c. 10 mm long, c. 11 mm diameter",
    v("seed_length", "c. 10 mm"),
    v("seed_width", "c. 11 mm")
  )
)

var_macrophylla <- taxon(
  "Strombosia ceylanica var. macrophylla",
  "variety",
  region = PM,
  P(324),
  C(
    "Shrub or small tree to 3 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 3 m")
  ),
  C(
    "Bole to 17 mm diameter",
    v("plant_diameter_breast_height", "to 17 mm")
  ),
  C(
    "Twigs to 6 mm diameter, finely lenticellate, usually drying yellowish brown",
    "twigs | size",
    "twigs | surface"
  ),
  C(
    "petioles stout, 11--22 mm long, 2--5 mm diameter, tuberculate",
    v("petiole_length", "11--22 mm"),
    v("petiole_width", "2--5 mm"),
    "petiole | surface"
  ),
  C("laminas obovate to broadly elliptic", k("leaf_shape")),
  C("23--35 x 9--14.5 cm", lw("leaf", "23--35 x 9--14.5 cm")),
  C("glossy when fresh", k("leaf_surface_reflectivity")),
  C(
    "papery to subcoriaceous when dry",
    "leaf | texture | dried state"
  ),
  C("smooth on both surfaces", "leaf | surface | smooth"),
  C("drying yellowish green", "leaf | colour | dried state"),
  C("apex acuminate or acute", k("leaf_apex_shape")),
  C("acumen 7--15 mm long", "leaf | size | acumen"),
  C(
    "midrib minutely prominent above, prominent and sharp beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins 9--12 pairs, prominent both surfaces (more so beneath)",
    veins
  ),
  C(
    "tertiary veins inconspicuous or flat above, prominent beneath",
    "leaf | venation | tertiary veins"
  ),
  C("Inflorescences sessile", "inflorescence | size | sessile"),
  C(
    "bracteoles 2, orbicular, deeply concave, to 0.5 x 0.5 mm",
    bracteole("to 0.5 x 0.5 mm"),
    "bracteoles | shape"
  ),
  C(
    "with red lepidote scales, denser towards apex, usually caducous",
    "bracteoles | indumentum"
  ),
  C(
    "Flower buds green, ovoid, c. 1 x 1 mm",
    lw("bud", "c. 1 x 1 mm", em = "flower bud"),
    "flower bud | colour",
    "flower bud | shape"
  ),
  C("calyx deeply 5-lobed", "calyx | division"),
  C("petals lanceolate", petal_shape("lanceolate", "lanceolate")),
  C("stamens 5", n("flower_fertile_stamens_count", "5")),
  C("filaments filiform, anthers oblong", "anthers | shape"),
  C("nectary disc present", "disc | presence"),
  C(
    "ovary superior, globular",
    k(
      "flower_ovary_position",
      note = "Flower buds only; mature flowers unknown."
    ),
    "ovary | shape"
  ),
  C("Mature flowers unknown", "flower | description | unknown"),
  C(
    "Fruit sessile or with a slightly stout stalk to 4 mm long, 2 mm diameter",
    "fruit stalk | size"
  ),
  C(
    "drupe green ripening red, globose",
    drupe,
    k("fruit_colour", "red", note = "Ripe colour."),
    k("fruit_shape")
  ),
  C(
    "c. 13 mm long, 13 mm diamater",
    v("fruit_length", "c. 13 mm"),
    v("fruit_width", "c. 13 mm")
  ),
  C("style caducous", "style | persistence"),
  C("endocarp thin, woody", "fruit | texture | endocarp"),
  C("Seeds globose", k("seed_shape")),
  C(
    "8--10 mm long, 8--10 mm diameter",
    v("seed_length", "8--10 mm"),
    v("seed_width", "8--10 mm")
  )
)

strombosia_javanica <- taxon(
  "Strombosia javanica",
  "species",
  region = PM,
  P(325),
  C(
    "Medium to big tree to 36 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 36 m")
  ),
  C(
    "Bole straight or fluted, to 61 cm diameter",
    k("stem_base_form"),
    v("plant_diameter_breast_height", "to 61 cm"),
    "bole | shape"
  ),
  C(
    "buttresses to 60 cm tall",
    k("stem_base_form"),
    "bole | size | buttresses"
  ),
  C(
    "Bark pinkish to purplish brown, fissured",
    k("bark_colour", "pinkish purplish brown", "pink brown"),
    k("bark_texture")
  ),
  C("inner bark pink", "inner bark | colour"),
  C("sapwood pale brown, hard", "sapwood | colour"),
  C("Twigs coarsely lenticellate, fissured or scaly", "twigs | surface"),
  C(
    "young twigs distinctly zig-zag, finely lenticellate or smooth",
    "twigs | shape | zig-zag"
  ),
  C(
    "petioles slender, 6--15(--18) mm long, 1--2 mm diameter, distal half thickened",
    v("petiole_length", "6--15(--18) mm"),
    v("petiole_width", "1--2 mm"),
    slender,
    "petiole | shape | thickened distally"
  ),
  C(
    "laminas ovate to elliptic, occasionally lanceolate or broadly elliptic",
    k("leaf_shape")
  ),
  C("5--14 x 2.7--6.6 cm", lw("leaf", "5--14 x 2.7--6.6 cm")),
  C("chartaceous", k("leaf_constitution")),
  C(
    "smooth above, finely tuberculate beneath",
    "leaf | surface | tuberculate"
  ),
  C("base narrowed or rounded", k("leaf_base_shape"), narrowed),
  C("margin entire", k("leaf_margin")),
  C("apex acuminate or acute", k("leaf_apex_shape")),
  C("acumen 2--8(--10) mm long", "leaf | size | acumen"),
  C(
    "midrib flat above, prominent above",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins 5--7 pairs, flat above, prominent beneath",
    veins
  ),
  C(
    "tertiary veins inconspicuous or flat above, prominent beneath",
    "leaf | venation | tertiary veins"
  ),
  C(
    "Inflorescences in fascicles of 3--7 flowers or flowers solitary",
    "inflorescence | arrangement | fascicle or solitary; fascicle has no level"
  ),
  C(
    "peduncles 5--10 mm long, puberulous",
    v("inflorescence_peduncle_length", "5--10 mm"),
    "peduncle | indumentum"
  ),
  C("bracts and bracteoles caduous", "bracts | persistence"),
  C(
    "pedicels filiform, 5--10 mm long, puberulous",
    v("pedicel_length", "5--10 mm"),
    "pedicel | indumentum"
  ),
  C(
    "calyx cupular, shortly 4--5-lobed, to 1 mm long, c. 3 mm diameter, glabrous",
    "calyx | size",
    "calyx | division"
  ),
  C(
    "petals 5, white to greenish white",
    n("flower_perianth_merism", "5"),
    k("flower_colour")
  ),
  C(
    "lanceolate, 8--10 x 2--3 mm",
    lw("flower_petal", "8--10 x 2--3 mm"),
    petal_shape("lanceolate", "lanceolate")
  ),
  C(
    "glabrous outside, densely hairy inside",
    "petals | indumentum"
  ),
  C("stamens 5", n("flower_fertile_stamens_count", "5")),
  C(
    "filaments flat, 1--2 mm long, hairy",
    v("flower_filament_length", "1--2 mm"),
    "filaments | indumentum"
  ),
  C(
    "anthers oblong, 1--1.5 mm long",
    v("flower_anther_length", "1--1.5 mm"),
    "anthers | shape"
  ),
  C(
    "nectary disc deeply 5-crenate, 1--1.5 mm diameter, 0.5--1 mm high",
    "disc | description"
  ),
  C(
    "ovary base immersed in the enlarged nectary disc, the exposed portion 1--3 mm long, 1--1.5 mm diameter",
    "ovary | size | exposed part only"
  ),
  C(
    "style terete 4--10 mm",
    v("flower_style_length", "4--10 mm"),
    style_shape("terete")
  ),
  C("ovule 1 per locule", ovule_1),
  C(
    "sessile or with a stout stalk to 7 mm long, 1--3 mm diameter",
    "fruit stalk | size"
  ),
  C(
    "calyx cup-shaped, adnate to about \u00be of the drupe",
    "calyx | persistence | in fruit"
  ),
  C(
    "drupes green ripening yellowish green, cream or yellow, glaucous when fresh",
    drupe,
    k(
      "fruit_colour",
      "yellowish green cream yellow",
      "yellow green cream",
      note = "Ripe colour."
    ),
    "fruit | surface | glaucous"
  ),
  C("ellipsoid or obovoid", k("fruit_shape")),
  C("5--22 x 2--17 mm", lw("fruit", "5--22 x 2--17 mm")),
  C("smooth", k("fruit_surface_texture")),
  C(
    "apex truncate; style persistent and forming a hard beak",
    "fruit | shape | apex"
  ),
  C(
    "Seed ellipsoid or obovoid",
    k("seed_shape"),
    "seed | shape | obovoid has no level"
  ),
  C(
    "3--18 mm long, 1--13 mm diameter",
    v("seed_length", "3--18 mm"),
    v("seed_width", "1--13 mm")
  ),
  S("Note"),
  P(326),
  C(
    "The fruits of Strombosia javanica are dispersed by short-nosed fruit bats (Cynopterus brachyotis)",
    k("dispersers", "short-nosed fruit bats", "bats")
  )
)

ximenia <- taxon(
  "Ximenia",
  "genus",
  P(326),
  C("Shrubs or treelets", k("plant_growth_form")),
  C("without a strong garlic smell", garlic),
  C("without tendrils", "plant | presence | tendrils"),
  C("thorns in the leaf axils", thorn("thorns")),
  C("Leaves spirally arranged", k("leaf_arrangement")),
  C("laminas penniveined", "leaf | venation"),
  C(
    "Inflorescences racemes or cymes, occasionally fascicles or umbellate, never repeatedly dichotomous, flowers rarely solitary",
    k("inflorescence_type"),
    "inflorescence | arrangement | fascicle has no level"
  ),
  C(
    "Flowers bisexual (elsewhere rarely unisexual)",
    k("flower_structural_sex_type", "bisexual")
  ),
  C("homostylous", "style | description | heterostyly"),
  C("calyx cupular, shortly 3--4(--5)-dentate", "calyx | division"),
  C(
    "petals 4, not splitting, free",
    n("flower_perianth_merism", "4"),
    petal_fusion("free", "free")
  ),
  C("glabrous outside, hairy inside", "petals | indumentum"),
  C(
    "stamens 8, alternately epipetalous and episepalous",
    n("flower_fertile_stamens_count", "8"),
    "stamens | arrangement | epipetalous"
  ),
  C(
    "filaments filiform, sigmoid near apex, glabrous",
    "filaments | shape"
  ),
  C(
    "connective thick, anthers large, staminodes none; nectary disc none",
    "anthers | description"
  ),
  C("ovary superior", k("flower_ovary_position")),
  C("partially (3--)4-locular at base", incomplete),
  C("style filiform", style_shape("filiform")),
  C(
    "stigma small and capitate, inconspicuously lobed",
    "stigma | shape"
  ),
  C("placentation basal", basal),
  C(
    "calyx not enlarged, nor splitting when mature",
    "calyx | persistence | in fruit"
  ),
  C("pericarp thin and fleshy", k("fruit_fleshiness")),
  C("endocarp crustaceous to woody", "fruit | texture | endocarp"),
  C("endosperm oily", "seed | description | endosperm")
)

bird_clause <- "the fleshy fruits are eaten and so dispersed by birds"
water_clause <- "the seeds that float in water are secondarily dispersed by sea or water currents"
birds <- k("dispersers", "birds", "birds")
currents <- k(
  "dispersers",
  "sea or water currents",
  "water_currents",
  note = "Secondary dispersal of the floating seeds."
)
ximenia_americana <- taxon(
  "Ximenia americana",
  "species",
  P(327),
  S("Note"),
  C(bird_clause, birds, src = "Guppy_1917"),
  C(bird_clause, birds, src = "Ridley_1930"),
  C(water_clause, currents, src = "Guppy_1917"),
  C(water_clause, currents, src = "Ridley_1930")
)

var_americana <- taxon(
  "Ximenia americana var. americana",
  "variety",
  region = PM,
  P(327),
  C(
    "Climbing shrub or small low branching tree to 3 m tall, hemiparasitic",
    k(
      "plant_growth_form",
      "climbing shrub tree",
      "shrub climber tree"
    ),
    v(
      "plant_height",
      "to 3 m",
      note = "Printed for 'climbing shrub or small low branching tree'."
    ),
    k("parasitic", "hemiparasitic", "hemiparasitic")
  ),
  C(
    "Bole to 12 cm diameter",
    v("plant_diameter_breast_height", "to 12 cm")
  ),
  C(
    "Twigs 3--6 mm diameter, lenticellate, young twigs straight",
    "twigs | size",
    "twigs | shape"
  ),
  C(
    "thorns 2--23 mm long",
    thorn("thorns"),
    "plant | armature | thorn length"
  ),
  C(
    "petioles slender, 4--10 mm long, 1--1.5 mm diameter",
    v("petiole_length", "4--10 mm"),
    v("petiole_width", "1--1.5 mm"),
    slender
  ),
  C(
    "laminas yellowish green turning brownish black",
    k("leaf_surface_colour", "yellowish green", "green_yellow")
  ),
  C("broadly elliptic to ovate", k("leaf_shape")),
  C("2.2--6.8 x 1.8--3.5 cm", lw("leaf", "2.2--6.8 x 1.8--3.5 cm")),
  C("coriaceous when fresh", k("leaf_constitution")),
  C("chartaceous when dry", "leaf | texture | dried state"),
  C(
    "not glaucous",
    k("leaf_glaucousness", "not glaucous", "not_glaucous")
  ),
  C("smooth on both surfaces", "leaf | surface | smooth"),
  C("base narrowed", narrowed),
  C("margin entire", k("leaf_margin")),
  C(
    "apex acute, rounded or emarginate",
    k("leaf_apex_shape"),
    "leaf | shape | emarginate apex has no level"
  ),
  C("occasionally toothed", "leaf | shape | toothed apex"),
  C(
    "midrib flat above, prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins (3--)5--6 pairs, flat above, prominent beneath",
    veins
  ),
  C(
    "tertiary veins reticulate, usually inconspicuous on both surfaces",
    "leaf | venation | tertiary veins"
  ),
  C(
    "Inflorescences umbellate-racemose, in clusters of 3--9 flowers per fascicle, 2--16(--22) mm long",
    k("inflorescence_type", "umbellate-racemose"),
    v("inflorescence_length", "2--16(--22) mm"),
    "inflorescence | count | flowers per fascicle"
  ),
  C(
    "peduncles 7--10 mm long",
    v("inflorescence_peduncle_length", "7--10 mm")
  ),
  C("bracts caducous", "bracts | persistence"),
  C(
    "bracteoles minute, to 1 x 1 mm, usually caducous",
    bracteole("to 1 x 1 mm"),
    "bracteoles | persistence"
  ),
  C("Flowers white or greenish white", k("flower_colour")),
  C("fragrant", k("flower_scent_production")),
  C(
    "pedicels filiform, 3--7.5 mm long, sparsely puberulous",
    v("pedicel_length", "3--7.5 mm"),
    "pedicel | indumentum"
  ),
  C(
    "calyx cupular, shortly 3--4(--5)-dentate, to 0.5 mm long, 1 mm diameter, margin minutely ciliate",
    "calyx | size",
    "calyx | division"
  ),
  C(
    "petals green outside, yellow inside",
    k("flower_colour", "green", em = "petal outer surface"),
    k("flower_colour", "yellow", em = "petal inner surface")
  ),
  C(
    "lanceolate, 5--6(--8) x 1--2 mm",
    lw("flower_petal", "5--6(--8) x 1--2 mm"),
    petal_shape("lanceolate", "lanceolate")
  ),
  C("glabrous outside, white hairy inside", "petals | indumentum"),
  C("stamens 8", n("flower_fertile_stamens_count", "8")),
  C(
    "filaments filiform, sigmoid near apex, 2--2.5 mm long",
    v("flower_filament_length", "2--2.5 mm"),
    "filaments | shape"
  ),
  C(
    "anthers oblong, 3.5--4 mm long, glabrous",
    v("flower_anther_length", "3.5--4 mm"),
    "anthers | shape"
  ),
  C(
    "ovary bottle-shaped, c. 4 x 2 mm",
    ovary_size("c. 4 x 2 mm"),
    "ovary | shape"
  ),
  C(
    "style filiform, c. 2 mm long",
    v("flower_style_length", "c. 2 mm"),
    style_shape("filiform")
  ),
  C("stigma small capitate", "stigma | shape"),
  C("ovule 1 in each locule", ovule_1),
  C(
    "stalks slender, 3--6 mm long, 1--1.5 mm diameter",
    "fruit stalk | size"
  ),
  C(
    "drupes green turning yellow, then ripening white",
    drupe,
    k("fruit_colour", "white", note = "Ripe colour.")
  ),
  C("obovoid, oblong or ovoid", k("fruit_shape")),
  C(
    "11--22 mm long, 8--17 mm diameter",
    v("fruit_length", "11--22 mm"),
    v("fruit_width", "8--17 mm")
  ),
  C(
    "apex rounded; style occasionally persistent",
    "fruit | shape | apex"
  ),
  C("Seed globose to subglobose", k("seed_shape")),
  C(
    "4--6 mm long, 4--8 mm diameter",
    v("seed_length", "4--6 mm"),
    v("seed_width", "4--8 mm")
  ),
  S("Ecology"),
  P(329),
  C(
    "It is evergreen in Peninsular Malaysia",
    k("leaf_phenology")
  ),
  C(
    "a root parasite that is non-host specific and infects even its own roots (autoparasitism)",
    k("parasitic", "root parasite", "root_parasitic"),
    src = "Teo_1997"
  )
)

own <- bind_rows(
  family,
  anacolosa,
  anacolosa_frutescens,
  erythropalum_scandens,
  harmandia_mekongensis,
  ochanostachys_amentacea,
  olax,
  olax_imbricata,
  olax_scandens,
  scorodocarpus_borneensis,
  strombosia,
  strombosia_ceylanica,
  var_ceylanica,
  var_macrophylla,
  strombosia_javanica,
  ximenia,
  ximenia_americana,
  var_americana
)
flags <- distinct(own, block, rank)

# ---- section paragraphs, inheritance, copy-down, output ----------------------
sections <- read_csv(
  file.path(raw_dir, "section_text.csv"),
  col_types = "ccic"
) |>
  transmute(
    block = taxon_name,
    population_region = if_else(
      flags$rank[match(block, flags$block)] %in% c("species", "variety"),
      PM,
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
stopifnot(all(sections$block %in% flags$block))

# Ximenia americana has no species description: its one local variety carries
# it, so only the variety receives genus and family values.
members <- flags |>
  filter(rank %in% c("species", "variety"), block != "Ximenia americana") |>
  mutate(
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2)
  )
with_pages <- mutate(own, pdf_page = printed_page - page_offset)
higher <- filter(with_pages, rank %in% c("family", "genus"))
lower_own <- filter(with_pages, rank %in% c("species", "variety"))
inherited <- flora_inherit_infraspecific(
  select(lower_own, -any_of("rank_scored_from")),
  members
)
copied <- flora_copy_down(higher, bind_rows(lower_own, inherited), members)
message("Not copied down:")
print(attr(copied, "rejected"), n = 50)
# Olax: the genus has "pericarp thin, spongy", so the family's fleshy fruit
# does not apply.
copied <- filter(
  copied,
  !(trait == "fruit_fleshiness" & word(block, 1) == "Olax")
)

out <- bind_rows(own, sections, inherited, copied) |>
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
  bind_rows(tibble(
    block = c(
      "Erythropalum",
      "Harmandia",
      "Ochanostachys",
      "Scorodocarpus"
    ),
    rank = "genus"
  )) |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status = "accepted",
    flag = case_when(
      rank == "family" ~
        "Family Distribution says 11 species; 10 accepted species headings are printed.",
      block %in%
        c("Erythropalum", "Harmandia", "Ochanostachys", "Scorodocarpus") ~
        "Monotypic genus; no genus description.",
      block == "Harmandia mekongensis" ~
        "Flower description taken from a Laos specimen (p. 309); kept unmapped.",
      block == "Strombosia ceylanica" ~
        "Species description plus two varieties with their own descriptions.",
      block == "Strombosia ceylanica var. macrophylla" ~
        "Described as new in 'Kew Bull. (in press)'; mature flowers unknown.",
      block == "Ximenia americana" ~
        "No species description; its one local variety (var. americana) carries it.",
      .default = NA_character_
    )
  ) |>
  left_join(
    out |>
      filter(!is.na(trait)) |>
      count(taxon_name, name = "n_mapped_rows"),
    by = "taxon_name"
  ) |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L)) |>
  select(taxon_name, taxon_rank, status, n_mapped_rows, flag) |>
  write_csv(file.path(raw_dir, "taxon_flags.csv"), na = "")
