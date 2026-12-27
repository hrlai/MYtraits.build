# SyahidaEmiza_2013: Pandaceae, Flora of Peninsular Malaysia ser. II vol. 4,
# pp. 339-351.
#
# Input:   the clauses typed below from the text layer of Pandaceae.pdf
#          (inst/extdata/myflora/FPM/); raw/section_text.csv (Distribution,
#          Ecology, Uses, ... paragraphs, verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/SyahidaEmiza_2013/raw/build_trait_data.R
#
# "--" stands for the printed range dash and " x " for the multiplication
# sign.

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
id <- "SyahidaEmiza_2013"
page_offset <- 332L # printed page minus pdf page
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
male <- "male flower"
female <- "female flower"
male_infl <- "male inflorescence"
female_infl <- "female inflorescence"
drupe <- k("fruit_type")
stipules <- k("leaf_stipule_presence", "stipules", "stipule_present")
crenate <- "toothed_crenate"
ovule_1 <- n("flower_ovules_per_functional_carpel_count", "1")
slit <- function(term) {
  k("flower_anther_dehiscence", term, "longitudinal_slit")
}
hairs <- function(trait, term, clean, em = NA) {
  k(trait, term, clean, em = em)
}
year_round <- c(
  k("flowering_time", strrep("y", 12), strrep("y", 12)),
  k("fruiting_time", strrep("y", 12), strrep("y", 12))
)
veins <- c("lateral veins | count", "lateral veins | surface | relief")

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
  "Pandaceae",
  "family",
  P(339),
  C(
    "Dioecious shrubs or small to medium-sized trees",
    k("sex_type"),
    k("plant_growth_form")
  ),
  C(
    "bole sometimes flutted or with buttresses",
    k(
      "stem_base_form",
      "fluted buttresses",
      "fluted buttressed",
      q = "sometimes",
      note = "Printed 'flutted'."
    )
  ),
  C("Branches plagiotrophic", "branches | arrangement | plagiotropic"),
  C(
    "Stipules small, one often inserted higher than the other",
    stipules,
    "stipule | arrangement"
  ),
  C(
    "Leaves petiolate, alternate, simple, margin entire, serrulate or crenate",
    k("leaf_petiole_presence", "petiolate", "petiole_present"),
    k("leaf_phyllotaxis"),
    k("leaf_compoundness"),
    k(
      "leaf_margin",
      "entire serrulate crenate",
      "entire toothed_serrate toothed_crenate"
    )
  ),
  C(
    "lamina base often asymmetric",
    k("leaf_base_shape", "asymmetric", "oblique", q = "often")
  ),
  C(
    "hairs simple, venation pinnate",
    "leaf | indumentum | hair type",
    "leaf | venation"
  ),
  C(
    "Inflorescences axillary fascicles (Microdesmis), or terminal (Galearia) or cauliflorous racemes to panicles (Galearia and Panda)",
    "inflorescence | arrangement | named genera"
  ),
  C(
    "male flowers generally in groups, female flowers usually singly or fewer per fascicle",
    "inflorescence | arrangement | flower clusters"
  ),
  C("bracts and bracteoles minute", "bracts | size"),
  C(
    "Flowers unisexual, small, (4--)5-merous, actinomorphic, pedicellate",
    k("flower_structural_sex_type"),
    n("flower_perianth_merism", "(4--)5"),
    k("flower_perianth_symmetry")
  ),
  C(
    "calyx cup-shaped at base, (4--)5-lobed",
    "calyx | shape",
    "calyx | division"
  ),
  C(
    "petals 5, free, valvate (Galearia) or imbricate (Panda and Microdesmis), longer than sepals, more-or-less straight to strongly convex (cucullate)",
    petal_fusion("free", "free"),
    "petals | arrangement | named genera",
    "petals | shape"
  ),
  C("disc absent", "disc | presence"),
  C(
    "stamens 5 in one series (Panda) or 10 in two series (Microdesmis) or (8 or) 10 or 15 in a single or two series (Galearia), often unequal in length, outer whorl stamens alternating with petals, inner whorl stamens alternating with sepals (Galearia)",
    "stamens | count | named genera",
    "stamens | arrangement"
  ),
  C("filaments free", filament_fusion("free", "free")),
  C(
    "anther 2-locular, locules parallel, dehiscing longitudinally",
    slit("dehiscing longitudinally"),
    "anthers | count | locules"
  ),
  C(
    "connective often thick, some species with apical appendage",
    "anthers | shape | connective"
  ),
  C("pistillode present", "pistillode | presence"),
  C(
    "ovary ovoid, superior",
    k("flower_ovary_position"),
    "ovary | shape"
  ),
  C(
    "(2--)3--4-locular (Panda), 2--5-locular (Galearia and Microdesmis)",
    "ovary | count | locules, named genera"
  ),
  C(
    "ovule single per locule, pendulous, anatropous or orthotropous",
    ovule_1,
    "ovules | description"
  ),
  C(
    "styles short or absent; stigmas simple, bifid or lacerated",
    "style | description",
    "stigma | division"
  ),
  C(
    "Fruit a drupe without a columella, tiny (Microdesmis) or large (Panda), laterally compressed or rounded (Galearia), surface often irregular",
    drupe,
    "fruit | shape | named genera",
    "fruit | surface | irregular"
  ),
  C(
    "mesocarp fleshy or woody; endocarp stony",
    k("fruit_fleshiness", "fleshy", "fleshy"),
    "fruit | texture | woody mesocarp, stony endocarp"
  ),
  C(
    "Seeds compressed, lacking obturators; cotyledons thin, flat, oily (Panda); endosperm copious",
    "seed | shape | compressed",
    "seed | description | cotyledons and endosperm"
  )
)

galearia <- taxon(
  "Galearia",
  "genus",
  P(340),
  C(
    "Shrubs to small trees (to sometimes medium-sized trees in G. maingayi)",
    k("plant_growth_form", "shrubs trees", "shrub tree")
  ),
  C(
    "bole sometimes fluted or with buttresses",
    k(
      "stem_base_form",
      "fluted buttresses",
      "fluted buttressed",
      q = "sometimes"
    )
  ),
  C(
    "leafy shoots each bearing a bud in its axil",
    "branches | description | axillary buds"
  ),
  C(
    "Stipules triangular, elongate or narrow, often thick, hairy outside, glabrous inside (except G. aristifera), entire or with side-lobes (in G. aristifera), caducous to late caducous",
    stipules,
    "stipule | shape",
    "stipule | indumentum",
    "stipule | persistence"
  ),
  C(
    "Leaves distichous without axillary buds",
    k("leaf_arrangement"),
    "leaf | description | axillary buds"
  ),
  C(
    "petioles short, round in cross-section, flat or channelled above, subglabrous to hairy, slightly pulvinate",
    "petiole | shape",
    "petiole | indumentum"
  ),
  C(
    "laminas asymmetric, one side broader, chartaceous to coriaceous",
    k("leaf_constitution"),
    "leaf | shape | asymmetric lamina"
  ),
  C("drying green to brown", "leaf | colour | dried state"),
  C(
    "base asymmetric, flat to recurved, without glands",
    k("leaf_base_shape", "asymmetric", "oblique"),
    "leaf | presence | glands"
  ),
  C(
    "margin entire (to sometimes slightly crenate in G. celebica Koord.",
    k("leaf_margin", "entire", "entire"),
    "leaf | margin | G. celebica, outside the region"
  ),
  C(
    "apex bluntly acuminate to caudate",
    k("leaf_apex_shape"),
    "leaf | shape | caudate apex has no level"
  ),
  C(
    "upper surface smooth, glabrous to hairy on midrib, lower surface smooth, generally more hairy",
    "leaf | indumentum | midrib and comparative",
    "leaf | surface | smooth"
  ),
  C(
    "venation pinnate, slightly raised or sunken above, prominent beneath, veins looped and closed towards margin; intercostal veins reticulate",
    "leaf | venation",
    "leaf | venation | tertiary veins"
  ),
  C(
    "Inflorescences terminal (to cauliflorous in G. celebica), single, sometimes very long, pendulous, racemes to panicles, flowers in cymose fascicles or female inflorescence often solitary, subglabrous to hairy",
    k(
      "inflorescence_type",
      "terminal racemes panicles",
      "terminal raceme panicle"
    ),
    "inflorescence | arrangement | pendulous, flower clusters",
    "inflorescence | indumentum"
  ),
  C(
    "Bracts elongate or minute and triangular, completely hairy or glabrous inside; bracteoles similar to bracts but smaller",
    "bracts | shape",
    "bracts | indumentum"
  ),
  C(
    "calyx 5-lobed, basal part cup-shaped or joined, triangular at tip",
    "calyx | division"
  ),
  C(
    "petals (4--)5, free, valvate, fleshy, of two types either convex or cucullate with thickened midrib inside glabrous or sometimes apex hairy, apex often hook-like; or more-or-less straight, tomentellous on both sides, apex acute",
    n("flower_perianth_merism", "(4--)5"),
    petal_fusion("free", "free"),
    "petals | shape",
    "petals | indumentum"
  ),
  C(
    "Male flowers usually in groups; pedicel hairy, terete; petals late caducous",
    "inflorescence | arrangement | flower clusters",
    "pedicel | indumentum",
    "petals | persistence"
  ),
  C(
    "stamens (8 or) 10 (or 15) in a single or in two whorls",
    n(
      "flower_fertile_stamens_count",
      "(8--)10(--15)",
      note = "Printed '(8 or) 10 (or 15)'."
    ),
    n(
      "flower_androecium_structural_whorls_count",
      "1--2",
      note = "Printed 'in a single or in two whorls'."
    )
  ),
  P(341),
  C(
    "whorls often of different lengths, short ones epipetalous, longer ones episepalous",
    "stamens | arrangement"
  ),
  C(
    "filaments thick, free or adnate to each other and the pistillode, glabrous or hairy",
    filament_fusion("free adnate to each other", "free connate adnate"),
    "filaments | indumentum"
  ),
  C(
    "anthers 2-locular, locules parallel to separated and almost horizontal, splitting lengthwise",
    slit("splitting lengthwise"),
    "anthers | count | locules"
  ),
  C(
    "pistillode columnar to obovoid, glabrous to hairy",
    "pistillode | shape"
  ),
  C(
    "Female flowers singly (or sometimes in threes in G. fulva); pedicel short but elongating in fruit stage, terete, hairy",
    "inflorescence | arrangement | flower clusters",
    "pedicel | indumentum"
  ),
  C(
    "calyx persistent; petals early caducous, straight, slightly cucullate or cucullate, glabrous to hairy",
    "calyx | persistence",
    "petals | persistence"
  ),
  C(
    "ovary ovoid, 2--5-locular, hirsute",
    n("flower_structural_carpels_count", "2--5"),
    "ovary | indumentum"
  ),
  C(
    "ovule single per locule, pendulous, anatropous",
    ovule_1,
    "ovules | description"
  ),
  C(
    "stigmas sessile, completely splitting once or in several species splitting several times, in G. maingayi stigmas inside the crater-like apex of fruit",
    "stigma | division"
  ),
  C(
    "Drupes bilaterally flattened and transversely elongate to ovoid to subglobular",
    drupe,
    k(
      "fruit_shape",
      "flattened ovoid subglobular",
      "flattened ovoid globoid"
    )
  ),
  C(
    "often ridged or 3--5-angled, hairy or glabrescent, 1--5-locular",
    k("fruit_surface_texture", "ridged", "ribbed", q = "often"),
    "fruit | indumentum | 'hairy or glabrescent'",
    "fruit | count | locules"
  ),
  C(
    "mesocarp fleshy or woody, endocarp bony, either thin and entire or thick with cavities, woody when dry",
    k("fruit_fleshiness", "fleshy", "fleshy"),
    "fruit | texture | woody mesocarp, bony endocarp"
  ),
  C("Seeds flattened, triangular", "seed | shape | flattened, triangular")
)

long_whorl <- "stamens | size | shorter whorl given relative to the longer"
galearia_aristifera <- taxon(
  "Galearia aristifera",
  "species",
  region = PM,
  P(342),
  C(
    "Small tree or woody straggling shrub, 6(--12) m tall",
    k("plant_growth_form", "tree shrub", "tree shrub"),
    v("plant_height", "6(--12) m"),
    "plant | habit | straggling"
  ),
  C(
    "Twigs terete, tawny tomentum",
    hairs("stem_hairs", "tomentum", "hairy"),
    "twigs | shape"
  ),
  C(
    "Stipules long, lanceolate, 6--10 x c. 1 mm, rather persistent, hispid both sides",
    lw("leaf_stipule", "6--10 x c. 1 mm"),
    stipules,
    "stipule | shape",
    "stipule | persistence",
    "stipule | indumentum"
  ),
  C(
    "petioles terete, 4--6 x c. 3 mm, densely pubescent",
    v("petiole_length", "4--6 mm"),
    v("petiole_width", "c. 3 mm"),
    "petiole | shape",
    "petiole | indumentum"
  ),
  C(
    "laminas elliptic-oblong, 17--18.5 x 5.5--7.5 cm, coriaceous",
    k("leaf_shape"),
    lw("leaf", "17--18.5 x 5.5--7.5 cm"),
    k("leaf_constitution")
  ),
  C("often drying yellowish green", "leaf | colour | dried state"),
  C(
    "glabrous above, puberulous beneath",
    hairs("leaf_hairs_adult_leaves", "glabrous", "glabrous", em = upper),
    hairs("leaf_hairs_adult_leaves", "puberulous", "hairy", em = lower)
  ),
  C(
    "base symmetric",
    "leaf | shape | base symmetric; the genus says asymmetric"
  ),
  C("margin entire", k("leaf_margin")),
  C(
    "apex acuminate to caudate",
    k("leaf_apex_shape"),
    "leaf | shape | caudate apex has no level"
  ),
  C(
    "midrib and lateral veins sunken above, prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins 5--7 pairs, intercostal venation reticulate, prominent beneath, hirsute especially along midrib of both surfaces, lateral veins and intercostal venation beneath",
    veins,
    "leaf | venation | tertiary veins",
    "leaf | indumentum | veins"
  ),
  C(
    "Bracts long, linear, 6--14 x c. 1 mm, hirsute",
    lw("flower_bract", "6--14 x c. 1 mm"),
    "bracts | shape",
    "bracts | indumentum"
  ),
  C(
    "Inflorescences terminal, pendulous in long tail-like, spike-like thyrses, 83--92 cm long, densely hirsute",
    k("inflorescence_type", "terminal thyrse", "terminal panicle"),
    v("inflorescence_length", "83--92 cm"),
    "inflorescence | arrangement | pendulous",
    "inflorescence | indumentum"
  ),
  C(
    "Flowers clustered in axils of long, narrow and persistent bracts",
    "inflorescence | arrangement | flower clusters",
    "bracts | persistence"
  ),
  C(
    "Male flowers subsessile or with short pedicels, c. 0.5 mm long, densely puberulous",
    v(
      "pedicel_length",
      "c. 0.5 mm",
      em = male,
      note = "Flowers 'subsessile or with' pedicels of this length."
    ),
    "pedicel | indumentum"
  ),
  C(
    "calyx 5-lobed, basal part cup-shaped, densely puberulous especially on outer surface",
    "calyx | division",
    "calyx | indumentum"
  ),
  C(
    "petals 5, cucullate, elliptic, base acute, margin entire, apex rounded to acute, bent inwards, glabrous on both sides",
    n("flower_perianth_merism", "5", em = male),
    petal_shape("cucullate elliptic", "hooded elliptical", em = male),
    "petals | indumentum"
  ),
  C(
    "stamens 10, in two whorls of different lengths",
    n("flower_fertile_stamens_count", "10"),
    n(
      "flower_androecium_structural_whorls_count",
      "2",
      note = "Printed 'two whorls'."
    )
  ),
  C(
    "the longer whorl c. 0.5 mm long, the shorter whorl half the length of the longer whorl",
    v("flower_stamen_length", "c. 0.5 mm", em = "longer stamens"),
    long_whorl
  ),
  C("filaments slender, glabrous", "filaments | shape"),
  C("anthers c. 0.2 mm long", v("flower_anther_length", "c. 0.2 mm")),
  C(
    "pistillode c. 0.5 mm long, pubescent especially on the top",
    "pistillode | size"
  ),
  C(
    "Female flowers and fruits unknown",
    "female flower | description | unknown"
  )
)

galearia_fulva <- taxon(
  "Galearia fulva",
  "species",
  region = PM,
  P(344),
  C(
    "Shrubs to medium-sized trees to 20 m tall",
    k("plant_growth_form"),
    v("plant_height", "to 20 m")
  ),
  C(
    "bole straight, to 0.5 m diameter, with buttress to 1.5 m high",
    v("plant_diameter_breast_height", "to 0.5 m"),
    k("stem_base_form", "buttress", "buttressed"),
    "bole | size | buttresses",
    "bole | shape"
  ),
  C(
    "outer bark greenish-brown, smooth sometimes with uneven surface, patchy dippled, shallowly fissured",
    k("bark_colour", "greenish brown", "green brown"),
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    "bark | surface | dippled"
  ),
  C(
    "inner bark pink granular or yellow to brown andsoft",
    "inner bark | colour"
  ),
  C("Sapwood yellowish, soft", "sapwood | colour"),
  C(
    "Twigs terete, usually pale brown to greyish yellow to brown or rusty-hairy to glabrescent",
    hairs("stem_hairs", "hairy glabrescent", "hairy glabrous"),
    "twigs | shape",
    "twigs | colour"
  ),
  C(
    "Stipules triangular to lanceolate, 1--3 x 0.3--0.5 mm, tomentose on both sides",
    lw("leaf_stipule", "1--3 x 0.3--0.5 mm"),
    stipules,
    "stipule | shape",
    "stipule | indumentum"
  ),
  C(
    "petioles terete or angular, 2--5 mm long, 1--2 mm thick",
    v("petiole_length", "2--5 mm"),
    v("petiole_width", "1--2 mm"),
    "petiole | shape"
  ),
  C(
    "laminas elliptic, oblong-elliptic, narrowly elliptic, oblong to broadly-oblong",
    k("leaf_shape")
  ),
  C(
    "9.5--24.5 x 1--9.5 cm, chartaceous to coriaceous",
    lw("leaf", "9.5--24.5 x 1--9.5 cm"),
    k("leaf_constitution")
  ),
  C(
    "glabrous above, densely pubescent at least on midrib and veins to glabrescent beneath",
    hairs("leaf_hairs_adult_leaves", "glabrous", "glabrous", em = upper),
    hairs(
      "leaf_hairs_adult_leaves",
      "pubescent glabrescent",
      "hairy glabrous",
      em = lower
    )
  ),
  C("base fairly acute to broadly rounded", k("leaf_base_shape")),
  C(
    "margin entire or slightly wavy",
    k("leaf_margin"),
    k("leaf_margin_posture")
  ),
  C("apex acuminate or acute, rarely blunt", k("leaf_apex_shape")),
  C(
    "midrib and lateral veins sunken above, prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins 5--7(--11) pairs, looped and closed towards margin",
    veins
  ),
  C(
    "intercostal venation oblique, reticulate, conspicuous on both surfaces",
    "leaf | venation | tertiary veins"
  ),
  C(
    "Bracts short, lanceolate, often less than 3 mm long, densely pubescent on both sides",
    v("flower_bract_length", "less than 3 mm", q = "often"),
    "bracts | shape",
    "bracts | indumentum"
  ),
  C(
    "Inflorescences pendulous, long tail-like, slender, spike-like thyrses, densely pubescent",
    k("inflorescence_type", "thyrse", "panicle"),
    "inflorescence | arrangement | pendulous",
    "inflorescence | indumentum"
  ),
  C(
    "Male inflorescences 30--100 cm long",
    v("inflorescence_length", "30--100 cm", em = male_infl)
  ),
  C(
    "Female inflorescences 15--40 cm long",
    v("inflorescence_length", "15--40 cm", em = female_infl)
  ),
  C(
    "Male flowers arising several together in small groups, always more than 3 flowers",
    "inflorescence | arrangement | flower clusters"
  ),
  C(
    "greenish, 2--2.5 mm diameter",
    k("flower_colour", "greenish", "green", em = male),
    v("flower_diameter", "2--2.5 mm", em = male)
  ),
  C(
    "pedicels 1--5 mm long, densely pubescent",
    v("pedicel_length", "1--5 mm", em = male),
    "pedicel | indumentum"
  ),
  C(
    "calyx 5-lobed, basal part joined, densely pubescent on both sides",
    "calyx | division",
    "calyx | indumentum"
  ),
  C(
    "petals 5, elliptic, cucullate, base acute, margin entire, apex acute, usually with hairs on abaxial surface or glabrous",
    n("flower_perianth_merism", "5", em = male),
    petal_shape("elliptic cucullate", "elliptical hooded", em = male),
    "petals | indumentum"
  ),
  C(
    "stamens 10, in two whorls of different lengths",
    n("flower_fertile_stamens_count", "10"),
    n(
      "flower_androecium_structural_whorls_count",
      "2",
      note = "Printed 'two whorls'."
    )
  ),
  C(
    "the longer whorl c. 0.3 mm long, shorter half the length of the longer whorl",
    v("flower_stamen_length", "c. 0.3 mm", em = "longer stamens"),
    long_whorl
  ),
  C("filaments slender, glabrous", "filaments | shape"),
  C("anthers c. 0.2 mm long", v("flower_anther_length", "c. 0.2 mm")),
  C(
    "pistillode 0.5--0.7 mm long, densely pubescent",
    "pistillode | size"
  ),
  C(
    "Female flowers usually singly or up to 3 flowers, sessile, subsessile or distinctly pedicellate",
    "inflorescence | arrangement | flower clusters"
  ),
  C(
    "with pedicels c. 2 mm long, c. 2 mm thick, elongating in fruit",
    v(
      "pedicel_length",
      "c. 2 mm",
      em = female,
      note = "Flowers 'sessile, subsessile or distinctly pedicellate'."
    ),
    "pedicel | size | thickness"
  ),
  C(
    "greenish, densely pilose",
    k("flower_colour", "greenish", "green", em = female),
    "flower | indumentum"
  ),
  C(
    "calyx 5-lobed, lobes triangular, basal part joined, apex slightly acute, densely pilose on both sides",
    "calyx | division",
    "calyx | indumentum"
  ),
  C(
    "petals (4--)5, ovate to elliptic, usually not or scarcely as long as the ovary, slightly concave, base and apex acute, usually with hairs on abaxial surface or glabrous; caducous",
    n("flower_perianth_merism", "(4--)5", em = female),
    petal_shape("ovate elliptic", "ovate elliptical", em = female),
    "petals | indumentum"
  ),
  C(
    "ovary 2-locular, 0.8--1 x 0.8--1 mm",
    n("flower_structural_carpels_count", "2"),
    lw("flower_ovary", "0.8--1 x 0.8--1 mm")
  ),
  C(
    "stigmas 0.5--0.7 mm long, splitting with long papillae at tip",
    v("flower_stigma_length", "0.5--0.7 mm"),
    "stigma | division"
  ),
  C(
    "Drupes small, ovoid, laterally flattened with ridges along the edges, transversely oblong to broadly ovate",
    drupe,
    k("fruit_shape", "ovoid laterally flattened", "ovoid flattened"),
    "fruit | shape | outline and ridges"
  ),
  C(
    "1--1.2 cm long, 0.7--0.8 cm wide, angular, 2-locular",
    v("fruit_length", "1--1.2 cm"),
    v("fruit_width", "0.7--0.8 cm"),
    "fruit | count | locules"
  ),
  C(
    "glabrous to sparsely pilose-hairy or velvety especially in young fruits",
    hairs(
      "fruit_surface_hairs",
      "glabrous pilose-hairy",
      "glabrous hairy"
    )
  ),
  C(
    "ripening green",
    k("fruit_colour", "green", "green", note = "Ripe colour.")
  ),
  C(
    "pericarp thin, c. 1 mm thick, hard",
    v("fruit_wall_thickness", "c. 1 mm"),
    "fruit | texture | hard"
  ),
  C("stalk to 1.2 cm long", "fruit stalk | size"),
  C(
    "Seeds narrowly oblong, slightly flattened, c. 1 mm long",
    "seed | shape | narrowly oblong, flattened",
    "seed | size | 'c. 1 mm' in a drupe 1--1.2 cm long, doubtful"
  ),
  S("Ecology"),
  C("The trees flower and fruit throughout the year", year_round)
)

months <- "nnnyyyyyyynn"
collected <- "Collection months ('have been collected between April and October')."
galearia_maingayi <- taxon(
  "Galearia maingayi",
  "species",
  region = PM,
  P(345),
  C(
    "Medium-sized tree, 20--27 m tall",
    k("plant_growth_form"),
    v("plant_height", "20--27 m")
  ),
  C(
    "bole 1.6--2 m diameter, straight sometimes fluted, or buttresses steep to thick, to 1.5 m high",
    v(
      "plant_diameter_breast_height",
      "1.6--2 m",
      note = "As printed; very thick for a tree 20--27 m tall."
    ),
    k(
      "stem_base_form",
      "fluted buttresses",
      "fluted buttressed",
      q = "sometimes"
    ),
    "bole | size | buttresses",
    "bole | shape"
  ),
  C(
    "outer bark light brown to brown-greenish or grey, smooth, patchy dippled, shallowly fissured",
    k(
      "bark_colour",
      "light brown brown greenish grey",
      "brown_light brown green grey"
    ),
    k("bark_texture", "smooth fissured", "smooth furrowed"),
    "bark | surface | dippled"
  ),
  C(
    "inner bark pinkish-brown, red-brown, green, yellow or brown, soft, fibrous",
    "inner bark | colour"
  ),
  C("Sapwood yellowish to orange brown, soft", "sapwood | colour"),
  C(
    "Twigs terete, whitish to pale brown, densely pubescent to glabrous",
    hairs("stem_hairs", "pubescent glabrous", "hairy glabrous"),
    "twigs | shape",
    "twigs | colour"
  ),
  C(
    "Stipules triangular, 0.8--1 x 0.6--0.7 mm, hairy outside, glabrous inside, early caducous",
    lw("leaf_stipule", "0.8--1 x 0.6--0.7 mm"),
    stipules,
    "stipule | shape",
    "stipule | indumentum",
    "stipule | persistence"
  ),
  C(
    "petioles angular, slightly channelled above, 0.5--1(--2) cm long, 1--2 mm thick, glabrescent",
    v("petiole_length", "0.5--1(--2) cm"),
    v("petiole_width", "1--2 mm"),
    "petiole | shape",
    "petiole | indumentum"
  ),
  C(
    "laminas oblong-elliptic, lanceolate or nearly broadly oblong",
    k("leaf_shape")
  ),
  C(
    "(5.5--)13.5--24(--30) x 2.5--8(--10) cm",
    lw("leaf", "(5.5--)13.5--24(--30) x 2.5--8(--10) cm")
  ),
  C("thinly coriaceous to coriaceous", k("leaf_constitution")),
  C(
    "glabrous, drying glossy green or brown above",
    hairs("leaf_hairs_adult_leaves", "glabrous", "glabrous", em = upper),
    "leaf | colour | dried state"
  ),
  C(
    "glabrous to glabrescent",
    hairs(
      "leaf_hairs_adult_leaves",
      "glabrous to glabrescent",
      "glabrous",
      em = lower
    )
  ),
  P(347),
  C("paler green beneath", "leaf | colour | comparative"),
  C(
    "base always oblique, cuneate to acute",
    k("leaf_base_shape", "oblique cuneate acute", "oblique cuneate acute")
  ),
  C(
    "margin entire or slightly wavy",
    k("leaf_margin"),
    k("leaf_margin_posture")
  ),
  C("apex acuminate or acute, rarely blunt", k("leaf_apex_shape")),
  C(
    "midrib and lateral veins sunken or slightly raised on upper surfaces, prominent beneath",
    "midrib | surface | relief"
  ),
  C("lateral veins 5--8 pairs", "lateral veins | count"),
  C(
    "intercostal venation reticulate, prominent on both surfaces, densely hairy especially along midrib and lateral veins on both surfaces or glabrous when mature",
    "leaf | venation | tertiary veins",
    "leaf | indumentum | veins"
  ),
  C(
    "Inflorescences pendulous racemes, long tail-like, slender, pale brown, densely tomentose",
    k("inflorescence_type", "racemes", "raceme"),
    "inflorescence | arrangement | pendulous",
    "inflorescence | indumentum"
  ),
  C(
    "Bracts short, 0.6--0.8 x 0.2--0.3 mm, glabrescent outside, glabrous inside",
    lw("flower_bract", "0.6--0.8 x 0.2--0.3 mm"),
    "bracts | indumentum"
  ),
  C(
    "Male inflorescences 13--21 cm long",
    v("inflorescence_length", "13--21 cm", em = male_infl)
  ),
  C(
    "Female inflorescences 3--8 cm long",
    v("inflorescence_length", "3--8 cm", em = female_infl)
  ),
  C(
    "Male flowers arising several together in small groups",
    "inflorescence | arrangement | flower clusters"
  ),
  C(
    "greenish white to yellowish, c. 2 mm diameter",
    k("flower_colour", em = male),
    v("flower_diameter", "c. 2 mm", em = male)
  ),
  C(
    "pedicels 4--6 mm long, densely hirsute",
    v("pedicel_length", "4--6 mm", em = male),
    "pedicel | indumentum"
  ),
  C(
    "calyx 5-lobed, basal part cup-shaped, c. 1 mm deep, apex acute, densely hirsute outside, glabrous inside",
    "calyx | division",
    "calyx | indumentum"
  ),
  C(
    "petals 5, spreading horizontally, oblong-elliptic to ovate, 3.1--3.5 x 0.8--1.4 mm",
    n("flower_perianth_merism", "5", em = male),
    lw(
      "flower_petal",
      "3.1--3.5 x 0.8--1.4 mm",
      em = male
    ),
    petal_shape("oblong elliptic ovate", "oblong elliptical ovate", em = male)
  ),
  C(
    "apex acute, tips inflexed and hook-like, margin entire, densely hirsute on both sides",
    "petals | indumentum"
  ),
  C(
    "stamens 10, in two whorls of different lengths, free",
    n("flower_fertile_stamens_count", "10"),
    n(
      "flower_androecium_structural_whorls_count",
      "2",
      note = "Printed 'two whorls'."
    ),
    filament_fusion("free", "free")
  ),
  C(
    "the longer whorl c. 0.8 mm long, the shorter whorl half the length of the longer whorl",
    v("flower_stamen_length", "c. 0.8 mm", em = "longer stamens"),
    long_whorl
  ),
  C(
    "connective with hairy apical appendage",
    k(
      "flower_anther_connective_extension",
      "with apical appendage",
      "present_general"
    )
  ),
  C("filaments slender, densely hirsute", "filaments | indumentum"),
  C(
    "anthers 0.2--0.3 mm long",
    v("flower_anther_length", "0.2--0.3 mm")
  ),
  C(
    "pistillode cylindric, c. 2 x 5 mm, densely pubescent",
    "pistillode | size"
  ),
  C(
    "Female flowers singly, pastel pink to brown, 2--2.5 mm diameter",
    k("flower_colour", "pink brown", "pink red_brown", em = female),
    v("flower_diameter", "2--2.5 mm", em = female),
    "inflorescence | arrangement | flower clusters"
  ),
  C(
    "pedicels thicker than those of male flowers, 2--4 mm long, elongating in fruit, densely hirsute",
    v("pedicel_length", "2--4 mm", em = female),
    "pedicel | indumentum"
  ),
  C(
    "calyx and petals as in male flowers",
    n(
      "flower_perianth_merism",
      "5",
      em = female,
      note = "'As in male flowers' (petals 5)."
    ),
    v(
      "flower_petal_length",
      "3.1--3.5 mm",
      em = female,
      note = "'As in male flowers' (petals 3.1--3.5 x 0.8--1.4 mm)."
    ),
    v(
      "flower_petal_width",
      "0.8--1.4 mm",
      em = female,
      note = "'As in male flowers' (petals 3.1--3.5 x 0.8--1.4 mm)."
    )
  ),
  C(
    "ovary (3--)4--5-locular, globose, c. 1 x 1 mm, ridged at apex",
    n("flower_structural_carpels_count", "(3--)4--5"),
    lw("flower_ovary", "c. 1 x 1 mm"),
    "ovary | shape"
  ),
  C(
    "stigma with 10 arms, irregularly lobed with bunches of fine processes, c. 0.4 mm long",
    v("flower_stigma_length", "c. 0.4 mm"),
    "stigma | division"
  ),
  C(
    "Drupes large, fleshy, subglobular to ovoid to angular-subglobular",
    drupe,
    k("fruit_fleshiness"),
    k("fruit_shape", "subglobular ovoid", "globoid ovoid")
  ),
  C(
    "to 4.5 cm long, 4 cm diameter when fresh",
    v("fruit_length", "to 4.5 cm", note = "Fresh fruit."),
    v("fruit_width", "to 4 cm", note = "Fresh fruit.")
  ),
  C(
    "2.5--3 cm long, 2.8--3 cm diameter when dry",
    "fruit | size | shrunken dried fruit"
  ),
  C("4--5-locular, obscurely 3--5-ridged", "fruit | count | locules"),
  C(
    "glabrous to subglabrous, smooth",
    hairs("fruit_surface_hairs", "glabrous to subglabrous", "glabrous"),
    k("fruit_surface_texture", "smooth", "smooth")
  ),
  C(
    "pale green, ripening green to yellow-brown, drying woody",
    k(
      "fruit_colour",
      "green yellow-brown",
      "green yellow brown",
      note = "Ripe colour."
    ),
    "fruit | texture | dried state"
  ),
  C(
    "pericarp thick-walled, c. 8 mm thick",
    v("fruit_wall_thickness", "c. 8 mm")
  ),
  C("stalks stout, to 4--5 mm thick", "fruit stalk | size"),
  C(
    "Seeds flattened, c. 7.5 mm long",
    v("seed_length", "c. 7.5 mm"),
    "seed | shape | flattened"
  ),
  S("Ecology"),
  P(348),
  C(
    "Flowers and fruits have been collected between April and October",
    k("flowering_time", months, months, note = collected),
    k("fruiting_time", months, months, note = collected)
  )
)

microdesmis <- taxon(
  "Microdesmis",
  "genus",
  P(348),
  C("Shrub or tree", k("plant_growth_form")),
  C(
    "Stipules triangular to ovate, persistent",
    stipules,
    "stipule | shape",
    "stipule | persistence"
  ),
  C(
    "alternate, simple",
    k("leaf_phyllotaxis"),
    k("leaf_compoundness")
  ),
  C(
    "petiole short, slender, usually channelled above",
    k("petiole_shape", "slender", "slender"),
    "petiole | shape"
  ),
  C("laminas elliptic to ovate", k("leaf_shape")),
  C(
    "base asymmetric",
    k("leaf_base_shape", "asymmetric", "oblique")
  ),
  C(
    "margin usually finely crenulate",
    k("leaf_margin", "crenulate", crenate, q = "usually")
  ),
  C(
    "Inflorescences axillary fascicles on a short peduncle",
    k("inflorescence_type", "axillary", "axillary"),
    "inflorescence | arrangement | fascicle has no level"
  ),
  C(
    "in male many flowered, or in female with fewer or a single flower",
    "inflorescence | count | many-flowered"
  ),
  C(
    "Bracts minute. Flowers minute with short pedicels",
    "bracts | size",
    "flower | size"
  ),
  C(
    "calyx 5-lobed, hairy on both sides, lobes imbricate",
    "calyx | division",
    "calyx | indumentum"
  ),
  C(
    "petals 5, imbricate, hairy on both sides",
    n("flower_perianth_merism", "5"),
    "petals | arrangement",
    "petals | indumentum"
  ),
  C(
    "stamens opposite the sepals, 5 (subgen. Microdesmis) or 10 (subgen. Ganitrocarpus) in two whorls, the outer with longer filaments",
    "stamens | count | named subgenera",
    "stamens | arrangement"
  ),
  C(
    "anthers parallel, opening by introrse or latrorse longitudinal slits",
    slit("longitudinal slits"),
    k(
      "flower_anther_orientation",
      "introrse latrorse",
      "introrse latrorse"
    )
  ),
  C(
    "connective slender, apex blunt or with a long extension",
    "anthers | shape | connective, two alternatives"
  ),
  C(
    "pistillode pentagonal in lower part and cylindrical in upper part (subgen. Microdesmis) or columnar (subgen. Ganitrocarpus)",
    "pistillode | shape"
  ),
  C(
    "ovary cylindrical with a flat top, (1--)2--5-locular, glabrous to slightly hairy",
    n("flower_structural_carpels_count", "(1--)2--5"),
    "ovary | shape",
    "ovary | indumentum"
  ),
  C("1 ovule per locule", ovule_1),
  C(
    "styles absent, stigmas completely split, with long, pectinate hairs",
    "style | description",
    "stigma | division"
  ),
  C(
    "Drupes tiny, ovoid to flattened ovoid, glabrous",
    drupe,
    k("fruit_shape", "ovoid flattened ovoid", "ovoid flattened"),
    hairs("fruit_surface_hairs", "glabrous", "glabrous")
  ),
  C(
    "pericarp and/or endocarp often warty because of thickened parts",
    k("fruit_surface_texture", "warty", "bumpy", q = "often")
  ),
  C(
    "mesocarp fleshy, endocarp hard",
    k("fruit_fleshiness", "fleshy", "fleshy"),
    "fruit | texture | endocarp"
  ),
  C(
    "Seeds compressed ovoid, without fleshy appendages",
    k("seed_shape", "compressed ovoid", "ovoid_flattened"),
    "seed | presence | appendages"
  )
)

calyx_lobe <- function(x, sex) {
  lw("flower_sepal", x, em = paste(sex, "flower calyx lobe"))
}
microdesmis_caseariifolia <- taxon(
  "Microdesmis caseariifolia",
  "species",
  region = PM,
  P(349),
  C(
    "Shrub to understorey tree, 1--10(--12) m tall",
    k("plant_growth_form"),
    v("plant_height", "1--10(--12) m")
  ),
  C(
    "bole 10(--20) cm diameter",
    v("plant_diameter_breast_height", "10(--20) cm")
  ),
  C(
    "outer bark grey to light yellow to dark brown or blackish, smooth sometimes with white patches",
    k(
      "bark_colour",
      "grey light yellow dark brown blackish",
      "grey yellow brown_dark black"
    ),
    k("bark_texture", "smooth", "smooth"),
    "bark | colour | patches"
  ),
  C(
    "inner bark greenish to whitish, orange-yellow or yellowish to reddish",
    "inner bark | colour"
  ),
  C("sapwood yellowish to pale brown", "sapwood | colour"),
  C(
    "Twigs terete, green, puberulous when young",
    "twigs | shape",
    "twigs | colour",
    "twigs | indumentum | young twigs only"
  ),
  C(
    "Stipules lanceolate to triangular, 1--2 x 0.5--0.7 mm, puberulous, caducous",
    lw("leaf_stipule", "1--2 x 0.5--0.7 mm"),
    stipules,
    "stipule | shape",
    "stipule | persistence | caducous; the genus says persistent"
  ),
  C(
    "petioles terete, short, 4--5 mm long, c. 1 mm thick, puberulous to subglabrous or glabrescent",
    v("petiole_length", "4--5 mm"),
    v("petiole_width", "c. 1 mm"),
    "petiole | shape",
    "petiole | indumentum"
  ),
  C(
    "laminas oblong-lanceolate to ovate to obovate, 7.5--17 x 3--7 cm",
    k("leaf_shape"),
    lw("leaf", "7.5--17 x 3--7 cm")
  ),
  C("papery to thinly coriaceous", k("leaf_constitution")),
  C(
    "usually drying bluish green above, slightly shiny, dull light green to brown beneath",
    "leaf | colour | dried state"
  ),
  C(
    "glabrous above, subglabrous to pubescent beneath",
    hairs("leaf_hairs_adult_leaves", "glabrous", "glabrous", em = upper),
    hairs(
      "leaf_hairs_adult_leaves",
      "subglabrous pubescent",
      "glabrous hairy",
      em = lower
    )
  ),
  C("base rounded to very acute", k("leaf_base_shape")),
  C(
    "margin finely crenulate with glandular teeth or older leaves entire",
    k("leaf_margin", "crenulate entire", "toothed_crenate entire"),
    "leaf | margin | glandular teeth"
  ),
  C(
    "sometime minutely pellucid-punctate",
    "leaf | surface | pellucid dots"
  ),
  C("apex with acumen to 1 cm long", "leaf | size | acumen"),
  C(
    "midrib, lateral veins and intercostal venation slightly prominent to prominent above, prominent beneath",
    "midrib | surface | relief"
  ),
  C(
    "lateral veins 4--8 pairs, arching to margin",
    "lateral veins | count"
  ),
  C(
    "intercostal venation reticulate, pubescent beneath especially along midrib and lateral veins",
    "leaf | venation | tertiary veins",
    "leaf | indumentum | veins"
  ),
  C(
    "Flowers clustered below leaves",
    "inflorescence | arrangement | flower clusters"
  ),
  C(
    "usually yellow (to white to greenish or orangish)",
    k(
      "flower_colour",
      "yellow",
      "yellow_orange",
      q = "usually"
    ),
    "flower | colour | aside 'to white to greenish or orangish'"
  ),
  C("fragrant", k("flower_scent_production")),
  C(
    "buds densely puberulous, 1--1.5 mm diameter",
    v("bud_width", "1--1.5 mm", em = "flower bud"),
    "flower bud | indumentum"
  ),
  C(
    "Male flowers 2--5 mm diameter",
    v("flower_diameter", "2--5 mm", em = male)
  ),
  C(
    "pedicels 2--5 mm, puberulous to subglabrous",
    v("pedicel_length", "2--5 mm", em = male),
    "pedicel | indumentum"
  ),
  C(
    "calyx lobes basally joined, ovate, 0.5--0.7 x 0.7--0.8 mm, puberulous outside, glabrous inside",
    calyx_lobe("0.5--0.7 x 0.7--0.8 mm", "male"),
    "calyx | shape",
    "calyx | indumentum"
  ),
  C(
    "petals oval, 1--1.5 x 0.7--1 mm",
    lw("flower_petal", "1--1.5 x 0.7--1 mm", em = male),
    petal_shape("oval", "elliptical", em = male)
  ),
  C(
    "apex rounded, often incurved, margin entire, pilose outside, subglabrous inside",
    "petals | indumentum"
  ),
  C(
    "stamens 10, in two whorls of different lengths",
    n("flower_fertile_stamens_count", "10"),
    n(
      "flower_androecium_structural_whorls_count",
      "2",
      note = "Printed 'two whorls'."
    )
  ),
  C(
    "the longer whorl 12--13 mm long, the shorter whorl half the length of the longer whorl",
    "stamens | size | '12--13 mm' in a flower 2--5 mm wide, probably 1.2--1.3 mm"
  ),
  C("filaments slender", "filaments | shape"),
  C("anthers c. 0.5 mm long", v("flower_anther_length", "c. 0.5 mm")),
  C(
    "connective with long apiculate extension",
    k(
      "flower_anther_connective_extension",
      "long extension",
      "long_extension"
    )
  ),
  C(
    "pistillode warty, 0.8--1.3 x 0.5--0.6 mm",
    "pistillode | size"
  ),
  C(
    "Female flowers 2--4 mm diameter",
    v("flower_diameter", "2--4 mm", em = female)
  ),
  C(
    "pedicels 1--2 mm, densely hirsute",
    v("pedicel_length", "1--2 mm", em = female),
    "pedicel | indumentum"
  ),
  C(
    "calyx lobes joined at base, ovate, c. 1 x 1.2 mm, puberulous",
    calyx_lobe("c. 1 x 1.2 mm", "female"),
    "calyx | shape",
    "calyx | indumentum"
  ),
  C(
    "petals elliptic-oval to obovate, 1--2.2 x 1.2--2 mm",
    lw("flower_petal", "1--2.2 x 1.2--2 mm", em = female),
    petal_shape("elliptic oval obovate", "elliptical obovate", em = female)
  ),
  C(
    "apex rounded, margin entire, ciliate, sparsely hairy to subglabrous on both surfaces",
    "petals | indumentum"
  ),
  C(
    "ovary 1.3--1.5 x 0.9--1.1 mm, glabrous, 2--3-locular",
    lw("flower_ovary", "1.3--1.5 x 0.9--1.1 mm"),
    n("flower_structural_carpels_count", "2--3"),
    "ovary | indumentum"
  ),
  C("ovule one per locule", ovule_1),
  C("stigma c. 0.5 mm long", v("flower_stigma_length", "c. 0.5 mm")),
  C(
    "Drupes pendent, warty or sometimes smooth",
    drupe,
    k("fruit_surface_texture", "warty", "bumpy", q = "usually"),
    k("fruit_surface_texture", "smooth", "smooth", q = "sometimes"),
    "fruit | arrangement | pendulous"
  ),
  C(
    "ovoid to globular, 5--7 mm long, 5--8 mm wide",
    k("fruit_shape", "ovoid globular", "ovoid globoid"),
    v("fruit_length", "5--7 mm"),
    v("fruit_width", "5--8 mm")
  ),
  C("pericarp thin, fleshy", k("fruit_fleshiness")),
  C(
    "ripening bright red, orange-yellow or reddish",
    k(
      "fruit_colour",
      "red orange-yellow reddish",
      "red orange yellow",
      note = "Ripe colour."
    )
  ),
  C("endocarp dark brown", "fruit | colour | endocarp"),
  C("calyx persistent", "calyx | persistence | in fruit"),
  C("stalk 1--3 mm long", "fruit stalk | size"),
  C(
    "Seeds c. 3.2 x 2 mm, black, prickly",
    lw("seed", "c. 3.2 x 2 mm"),
    k("seed_colour", "black", "black"),
    k("seed_surface_texture", "prickly", "spiny")
  ),
  S("Ecology"),
  C("It flowers and fruits throughout the year", year_round)
)

own <- bind_rows(
  family,
  galearia,
  galearia_aristifera,
  galearia_fulva,
  galearia_maingayi,
  microdesmis,
  microdesmis_caseariifolia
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

members <- flags |>
  filter(rank == "species") |>
  mutate(genus = word(block, 1), group = NA_character_, species = block)
with_pages <- mutate(own, pdf_page = printed_page - page_offset)
copied <- flora_copy_down(
  filter(with_pages, rank != "species"),
  filter(with_pages, rank == "species"),
  members
)
message("Not copied down:")
print(attr(copied, "rejected"), n = 50)
# "Female flowers and fruits unknown": Galearia aristifera takes no fruit,
# seed or ovary values from its genus or family.
copied <- filter(
  copied,
  !(block == "Galearia aristifera" &
    str_detect(trait, "^(fruit|seed|flower_ov|flower_structural_carpels)"))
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
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status = "accepted",
    flag = if_else(
      block == "Galearia aristifera",
      "Female flowers and fruits unknown: no fruit, seed or ovary value copied down.",
      NA_character_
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
