# Wong_1996: Loganiaceae, Tree Flora of Sabah and Sarawak vol. 2, pp. 189-223.
#
# Input:   raw/description_text.csv (species descriptions, verbatim from the
#          text layer of Loganiaceae.pdf, "[p. 203]" at a page break);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs and key
#          annotations, verbatim); family and genus clauses typed below.
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Wong_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Wong_1996"
page_offset <- 182L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

carpels <- "flower_structural_carpels_count"
locules <- "Ovary locules counted as carpels."
# terms of this treatment not in the shared dictionary
local_terms <- list(
  flower_petal_shape = c(
    "\\bsemi-orbicular\\b" = "semicircular",
    "\\bovate\\b" = "ovate",
    "\\blanceolate\\b" = "lanceolate",
    "\\belliptic\\b" = "elliptical"
  ),
  fruit_shape = c("\\belipsoid\\b" = "ellipsoid")
)
for (t in names(local_terms)) {
  dict[[t]] <- c(local_terms[[t]], dict[[t]])
}

# ---- family and genera, clause by clause --------------------------------------
petiole_scales <- "petiole | description | axillary scales, ochrea"
surface <- "leaf | surface"
veins <- "leaf veins | venation"

family <- taxon(
  "Loganiaceae",
  "family",
  P(189),
  C(
    "Trees, shrubs, woody climbers, stranglers, epiphytes or herbs",
    k("plant_growth_form"),
    k("plant_growth_substrate")
  ),
  C(
    "Leaves opposite, simple, entire",
    k("leaf_phyllotaxis"),
    k("leaf_compoundness"),
    k("leaf_margin")
  ),
  C("stipules absent", k("leaf_stipule_presence", "absent", "stipule_absent")),
  C(
    "petiole bases expanded on the margins and joining between leaves to form an ochrea around the node (Mitrasacme, Mitreola and Norrisia)",
    petiole_scales
  ),
  C(
    "Inflorescence terminal or axillary, a cyme, raceme, thyrse or a solitary flower",
    k(
      "inflorescence_type",
      "terminal axillary cyme raceme solitary",
      "terminal axillary cyme raceme solitary"
    )
  ),
  C(
    "Flower nearly always bisexual",
    k("flower_structural_sex_type", q = "nearly always")
  ),
  C(
    "radially symmetrical",
    k(
      "flower_perianth_symmetry",
      "radially symmetrical",
      "actinomorphic_general"
    )
  ),
  C(
    "(4--)5-merous",
    n("flower_perianth_merism", "(4--)5")
  ),
  C(
    "sepals united or free, valvate or imbricate",
    k("flower_sepal_fusion", "united free", "connate free"),
    "sepals | arrangement"
  ),
  C(
    "petals fused and forming a tube, lobes (4--)5, valvate, imbricate or contorted in bud",
    petal_fusion("fused", "connate"),
    "corolla lobes | arrangement"
  ),
  C(
    "stamens inserted on the corolla tube, alternate with corolla lobes",
    "stamens | arrangement"
  ),
  C(
    "anthers basifixed or rarely dorsifixed, dehiscing lengthwise",
    k("flower_anther_attachment"),
    k("flower_anther_dehiscence")
  ),
  C("disc sometimes present", "disc | presence"),
  C("ovary superior", k("flower_ovary_position", "superior", "superior")),
  C(
    "usually 2-locular, rarely 1- or 4-locular",
    n(carpels, "2", q = "usually", note = locules),
    n(carpels, "4", q = "rarely", note = locules),
    "ovary | count | rarely 1-locular (Fagraea, two parietal placentas)"
  ),
  C(
    "ovule 1--many per locule, amphitropous or anatropous",
    "ovules | count",
    "ovules | description"
  ),
  C("placentation axile", k("flower_gynoecium_placentation")),
  C("style usually one", "style | count"),
  C(
    "stigma knob-like or club-shaped or faintly or deeply bifid",
    "stigma | shape"
  ),
  C("Fruit a berry, capsule or drupe", k("fruit_type")),
  C("Seeds 1--many, with copious endosperm", "seeds | count"),
  C("embryo minute, straight", "seeds | description | embryo")
)

fagraea <- taxon(
  "Fagraea",
  "genus",
  P(191),
  C(
    "Trees, shrubs, woody climbers, stranglers or epiphytes",
    k("plant_growth_form"),
    k("plant_growth_substrate")
  ),
  C("buttresses absent or very small", "buttresses | presence"),
  C(
    "Leaves strap-shaped, elliptic, lanceolate, oblanceolate, obovate to broadly ovate",
    k("leaf_shape"),
    "leaf | shape | strap-shaped"
  ),
  C("pinnately nerved", veins),
  C("thin- to thick-coriaceous", k("leaf_constitution")),
  C(
    "margin mostly entire or crenulate (F. crenulata)",
    k("leaf_margin", "entire", "entire", q = "mostly"),
    "leaf margin | shape | F. crenulata, not in Sabah or Sarawak"
  ),
  C(
    "mostly glabrous",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous", q = "mostly")
  ),
  C(
    "petioles indistinct to distinct, developing axillary scales above the base that loosely clasp the node (section Fagraea) or at the very base and tightly clasping the node (sections Cyrtophyllum and Racemosae)",
    petiole_scales
  ),
  C(
    "Inflorescences terminal or rarely axillary",
    k("inflorescence_type")
  ),
  C(
    "either without any branches (with only a solitary flower) or cyme-like, with well-developed primary branches that rebranch 1--6 times (sections Fagraea and Cyrtophyllum)",
    k("inflorescence_type", "solitary cyme-like", "solitary cyme"),
    "inflorescence | branching"
  ),
  C(
    "branches typically very condensed and grouped as distinct tiers along the main axis (section Racemosae)",
    "inflorescence | branching"
  ),
  C("bracts small and scale-like", "bracts | description"),
  C(
    "bracteoles subtending flowers 2--3 pairs, small or in some species very large and forming an involucre around the flower",
    "bracteoles | count"
  ),
  C("Flowers small to very large", "flowers | size"),
  C("5-merous", n("flower_perianth_merism", "5")),
  C(
    "calyx with a firm cup-like basal part, lobes imbricate",
    "calyx | shape",
    "calyx lobes | arrangement"
  ),
  C(
    "corolla mostly creamy-white",
    k(
      "flower_colour",
      "creamy-white",
      "white_cream",
      em = "corolla",
      q = "mostly"
    )
  ),
  C(
    "either tubular, salverform or narrowly to widely infundibular",
    k("flower_shape")
  ),
  C(
    "lobes contorted, shorter than to as long as the tube",
    "corolla lobes | arrangement",
    "corolla lobes | size"
  ),
  C("stamens included or exsert", "stamens | arrangement"),
  C("ovary one-locular", "ovary | count | one-locular"),
  C("ovules many", "ovules | count"),
  C(
    "in 2 parietal placentas",
    n(
      carpels,
      "2",
      note = "Parietal placentas counted as carpels; ovary one-locular."
    ),
    k("flower_gynoecium_placentation")
  ),
  C(
    "style as long as corolla tube or distinctly longer",
    "style | size"
  ),
  P(192),
  C("stigma capitate, slightly 2-lobed", "stigma | shape"),
  C(
    "Fruit a berry, apex with persistent remains of style",
    k("fruit_type"),
    "fruit | description | style remains"
  ),
  C(
    "Seeds many, irregularly angular (sections Cyrtophyllum and Racemosae) or ellipsoid-rounded (section Fagraea)",
    "seeds | count",
    "seeds | shape | differs by section"
  )
)

geniostoma <- taxon(
  "Geniostoma",
  "genus",
  P(218),
  C("Shrubs or treelets", k("plant_growth_form")),
  C("Leaves pinnately nerved", veins),
  C(
    "petioles distinct or very short, the base expanded to form a distinct cup-like ochrea",
    petiole_scales
  ),
  C(
    "Inflorescence axillary, sometimes at leafless nodes",
    k("inflorescence_type"),
    "inflorescence | arrangement | at leafless nodes"
  ),
  C(
    "a cyme or sometimes a solitary flower",
    k("inflorescence_type", "cyme", "cyme", q = "usually"),
    k("inflorescence_type", "solitary", "solitary", q = "sometimes")
  ),
  C("minute bracteoles often present", "bracteoles | presence"),
  C("Flowers (4--)5-merous", n("flower_perianth_merism", "(4--)5")),
  C(
    "gynodioecious (with female and bisexual flowers together)",
    k("sex_type", "gynodioecious", "gynodioecious")
  ),
  C(
    "sepals fused at the very base, margin ciliate",
    k("flower_sepal_fusion", "fused", "connate"),
    "sepals | indumentum"
  ),
  C(
    "corolla campanulate to rotate, greenish white",
    k("flower_shape"),
    k("flower_colour", "greenish white", "white_cream", em = "corolla")
  ),
  C("lobes imbricate or contorted in bud", "corolla lobes | arrangement"),
  C(
    "outside glabrous or short-hairy, inside glabrous or densely woolly, especially at the throat",
    "corolla | indumentum"
  ),
  C(
    "stamens inserted in the throat, exsert, filaments usually short",
    "stamens | arrangement",
    "filaments | size"
  ),
  C("anthers 2-locular", "anthers | count"),
  C("ovary 2-locular", n(carpels, "2", note = locules)),
  C("ovules many", "ovules | count"),
  C("style often very short", "style | size"),
  C(
    "stigma club-shaped or ellipsoid to globular, about as large as the ovary",
    "stigma | shape"
  ),
  C(
    "Fruit a capsule, splitting into 2 parts",
    k("fruit_type"),
    k("fruit_dehiscence")
  ),
  C(
    "Seeds numerous, ellipsoid to subglobular, intruded on the hilar side",
    k("seed_shape", "ellipsoid subglobular", "ellipsoid globoid"),
    "seeds | count"
  ),
  C("minutely warty", "seeds | surface"),
  C("embedded in a juicy pulp", "seeds | description | in juicy pulp")
)

norrisia <- taxon(
  "Norrisia",
  "genus",
  P(220),
  C("Trees", k("plant_growth_form")),
  C(
    "Twigs often terete, covered with brown hairs when young",
    k("stem_shape", em = "twigs", q = "often"),
    "twigs | indumentum | when young"
  ),
  C("Leaves elliptic to oblong", k("leaf_shape")),
  C(
    "base attenuate to cuneate, apex rounded to acute or acuminate",
    k("leaf_base_shape", "attenuate cuneate", "attenuate cuneate"),
    k("leaf_apex_shape", "rounded acute acuminate", "rounded acute acuminate")
  ),
  C("pinnately veined", veins),
  C(
    "petiole bases connected by a ridge-like thickening or forming a low inconspicuous ochrea not more than 1 mm high",
    petiole_scales
  ),
  C(
    "Inflorescence terminal, densely brown-hairy, a dichasially-branched to compound cyme, many-flowered",
    k("inflorescence_type", "terminal cyme", "terminal cyme"),
    "inflorescence | indumentum",
    "inflorescence | count | many-flowered"
  ),
  C("bracts narrowly triangular", "bracts | shape"),
  C(
    "Flowers fragrant, subsessile, with two pairs of decussate bracteoles at the base",
    k("flower_scent_production"),
    "pedicel | size | subsessile",
    "bracteoles | count"
  ),
  C(
    "calyx cupular, tube very short, lobes broadly rounded, densely hairy outside, glabrous inside",
    "calyx | shape",
    "calyx | indumentum"
  ),
  C(
    "corolla salver-shaped, creamy to yellowish, densely hairy outside, lobes valvate in bud",
    k("flower_shape"),
    k(
      "flower_colour",
      "creamy yellowish",
      "white_cream yellow_orange",
      em = "corolla"
    ),
    "corolla | indumentum",
    "corolla lobes | arrangement"
  ),
  C("stamens inserted between the corolla lobes", "stamens | arrangement"),
  C(
    "ovary obovoid, densely short-hairy, 2-locular, ovules many",
    n(carpels, "2", note = locules),
    "ovary | shape",
    "ovary | indumentum",
    "ovules | count"
  ),
  C(
    "style terete, stigma knob-like and slightly bilobed",
    style_shape("terete"),
    "stigma | shape"
  ),
  C(
    "Fruits capsular, splitting down the septa into 2 parts",
    k("fruit_type", "capsular", "capsule"),
    k("fruit_dehiscence")
  ),
  C("Seeds few to many", "seeds | count"),
  C(
    "small, spindle-shaped, glabrous, smooth",
    k("seed_shape"),
    k("seed_surface_hairs", "glabrous", "glabrous"),
    k("seed_surface_texture")
  ),
  C("endosperm fleshy", "seeds | description | endosperm")
)

# Not in the flora as numbered genera: growth form only (issue #333).
key_genus <- function(name, page, text, ...) {
  taxon(name, "genus", P(page), S("Key to genera (annotation)"), C(text, ...))
}
key_genera <- bind_rows(
  key_genus(
    "Mitrasacme",
    190,
    "Wiry, low, usually clump-forming herbs",
    k("plant_growth_form", "herbs", "herb")
  ),
  key_genus(
    "Mitreola",
    190,
    "Low herb, less than 0.5 m high",
    k("plant_growth_form")
  ),
  key_genus(
    "Strychnos",
    190,
    "Woody climbers or rarely shrubs or treelets",
    k("plant_growth_form", "Woody climbers", "climber_woody", q = "usually"),
    k("plant_growth_form", "shrubs treelets", "shrub tree", q = "rarely")
  ),
  key_genus(
    "Gelsemium",
    191,
    "Liana or straggling shrub",
    k("plant_growth_form")
  )
)

# ---- species, by a clause parser ----------------------------------------------
# A description is split into sentences, ";" pieces and "," chunks. A chunk
# takes the organ it starts with, else that of the chunk before it in the piece;
# neighbouring chunks of one organ make one clause.
organs <- c(
  "inner bark" = "^inner bark",
  "leaf surfaces" = "^(upper|lower) (and|surface|side)",
  "petiole base" = "^(the )?((expanded )?bases? (with|forming)|auricles)",
  "leaf base" = "^(leaf )?base\\b",
  "leaf margin" = "^margins?\\b",
  "leaf apex" = "^apex\\b",
  "leaf veins" = "^(midrib|lateral veins|intercostals? veins|the distalmost)",
  "petiole" = "^petioles?\\b",
  "peduncle" = "^peduncles?\\b",
  "inflorescence bracts" = "^bracts subtending",
  "bracts" = "^bracts\\b",
  "bracteoles" = "^bracteoles\\b",
  "inflorescence branches" = "^(main axis|first branch|primary branches|branches \\()",
  "pedicel" = "^(flowers )?((subsessile or )?with )?pedicels?\\b",
  "calyx" = "^calyx\\b",
  "corolla tube" = "^(corolla )?tube\\b",
  "corolla lobes" = "^corolla lobes\\b",
  "corolla" = "^corolla\\b",
  "corolla parts" = "^((the )?upper (inflated )?part|narrowed|expanded upper|contracted)",
  "filaments" = "^(stamens? (with )?)?filaments?\\b",
  "stamens" = "^stamens\\b",
  "anthers" = "^anthers\\b",
  "ovary" = "^ovary\\b",
  "style" = "^style\\b",
  "stigma" = "^stigma\\b",
  "pistil" = "^pistil\\b",
  "fruit calyx" = "^fruit calyx\\b"
)
sentence_organs <- c(
  "branches" = "^Branches",
  "bark" = "^Bark",
  "wood" = "^(Wood|Sapwood)",
  "leaf" = "^Leaves",
  "leaf base" = "^Leaf base",
  "inflorescence" = "^Inflorescence",
  "infructescence" = "^Infructescence",
  "bracteoles" = "^Bracteoles",
  "flowers" = "^Flower",
  "fruit" = "^Fruit",
  "seeds" = "^Seeds"
)
organ_of <- function(x, tab) names(tab)[match(TRUE, str_detect(x, tab))]

cat_rows <- \(trait, x, em = NA) {
  flora_cat_rows(trait, x, dict, em = as.character(em))
}
size_rows <- function(len, wid, x, em = NA_character_) {
  flora_size_rows(len, wid, str_replace(x, "across", "diameter"), em = em)
}
len_rows <- \(trait, x, em = NA_character_) size_rows(trait, NA, x, em)
count_flowers <- function(x) {
  m <- str_match(
    x,
    "^(?:(?:an? )?((?:[\\d\u2013()]+))-flowered|Flowers ([\\d\u2013]+) in)"
  )
  count <- coalesce(m[2], m[3])
  if (!is.na(count)) {
    flora_count_rows("flowers_per_inflorescence", x, count, cq_text = count)
  }
}

score <- function(organ, x) {
  switch(
    organ,
    habit = bind_rows(
      cat_rows("plant_growth_form", x),
      cat_rows("plant_growth_substrate", x),
      cat_rows("stem_base_form", x),
      cat_rows("root_system_type", x),
      flora_value_rows(
        "plant_height",
        coalesce(flora_grab(x, "tall"), ""),
        cq_text = x
      ),
      # "to 20 m tall, 12 cm diameter": the "to" covers both
      flora_value_rows(
        "stem_diameter",
        str_replace(coalesce(flora_grab(x, "diam"), ""), "^(?=\\d)", "to ")
      )
    ),
    branches = cat_rows("stem_shape", x, "branches"),
    bark = bind_rows(cat_rows("bark_colour", x), cat_rows("bark_texture", x)),
    leaf = bind_rows(
      cat_rows("leaf_constitution", x),
      cat_rows("leaf_shape", x),
      cat_rows("leaf_hairs_adult_leaves", x),
      size_rows("leaf_length", "leaf_width", x)
    ),
    `leaf base` = cat_rows("leaf_base_shape", x),
    `leaf margin` = if (!str_detect(x, "when dry")) {
      cat_rows("leaf_margin_posture", x)
    },
    `leaf apex` = cat_rows("leaf_apex_shape", x),
    petiole = len_rows("petiole_length", x),
    inflorescence = bind_rows(
      cat_rows("inflorescence_type", x),
      count_flowers(str_remove(x, "^Inflorescence ")),
      size_rows("inflorescence_length", "inflorescence_diameter", x)
    ),
    peduncle = len_rows("inflorescence_peduncle_length", x),
    bracts = len_rows("flower_bract_length", x),
    bracteoles = len_rows("flower_bracteole_length", x),
    pedicel = len_rows("pedicel_length", x),
    flowers = bind_rows(
      cat_rows("flower_colour", x),
      cat_rows("inflorescence_type", x),
      count_flowers(x)
    ),
    `calyx lobes` = size_rows(
      "flower_sepal_length",
      "flower_sepal_width",
      x,
      "calyx lobe"
    ),
    corolla = bind_rows(
      cat_rows("flower_shape", x),
      cat_rows("flower_colour", x, "corolla"),
      cat_rows("flower_scent_production", x),
      len_rows("flower_length", x, "corolla")
    ),
    `corolla tube` = len_rows("flower_tube_length", x, "corolla tube"),
    `corolla lobes` = bind_rows(
      cat_rows("flower_petal_shape", x, "corolla lobe"),
      cat_rows("flower_colour", x, "corolla lobe"),
      size_rows(
        "flower_corolla_lobe_length",
        "flower_petal_width",
        x,
        "corolla lobe"
      )
    ),
    stamens = len_rows("flower_stamen_length", x),
    filaments = len_rows("flower_filament_length", x),
    anthers = bind_rows(
      len_rows("flower_anther_length", x),
      cat_rows("flower_anther_colour", x)
    ),
    ovary = len_rows("flower_ovary_length", x),
    style = len_rows("flower_style_length", x),
    fruit = bind_rows(
      cat_rows("fruit_shape", x),
      size_rows("fruit_length", "fruit_width", x),
      cat_rows("fruit_colour", x) |>
        bind_rows() |>
        mutate(
          notes = if (!str_detect(x, "ripe")) {
            "Only colour printed; ripeness not stated."
          }
        )
    ),
    seeds = bind_rows(
      cat_rows("seed_shape", x),
      cat_rows("seed_colour", x),
      size_rows("seed_length", "seed_width", x)
    )
  )
}

parse_species <- function(name, section, page, text) {
  breaks <- as.integer(str_match_all(text, "\\[p\\. (\\d+)\\]")[[1]][, 2])
  sentences <- flora_split_sentences(
    str_remove(str_replace_all(text, "\\[p\\. \\d+\\] ", "@"), "\\.$")
  )
  chunks <- map_dfr(seq_along(sentences), \(i) {
    s <- sentences[i]
    main <- if (i == 1) "habit" else organ_of(s, sentence_organs)
    stopifnot(!is.na(main))
    whorl <- "corolla"
    map_dfr(flora_split_pieces(s, ";"), \(p) {
      organ <- main
      x <- flora_split_pieces(p, ",")
      o <- character()
      for (j in seq_along(x)) {
        y <- str_remove(x[j], "^@")
        organ <- coalesce(
          if (str_detect(y, "^lobes\\b")) paste(whorl, "lobes"),
          organ_of(if (i == 1) "" else str_to_lower(y), organs),
          organ
        )
        if (organ %in% c("calyx", "corolla")) {
          whorl <- organ
        }
        o[j] <- organ
      }
      tibble(organ = o, x, piece = paste(i, p))
    })
  }) |>
    mutate(
      page = c(page, breaks)[
        1 + lag(cumsum(str_count(x, "@")), default = 0) + str_starts(x, "@")
      ],
      x = str_remove_all(x, "@"),
      clause = consecutive_id(piece, organ)
    )
  clauses <- map(split(chunks, chunks$clause), \(cl) {
    rows <- map2_dfr(cl$organ, cl$x, \(organ, x) {
      hand <- by_hand[[x]]
      r <- if (is.null(hand)) {
        score(organ, x)
      } else {
        map_dfr(as_scorers(hand), \(f) {
          if (is.function(f)) f(x) else unmapped(str_split_1(f, " \\| "))
        })
      }
      if (is.null(r) || !nrow(r)) {
        r <- unmapped(c(organ, flora_character_of(x)))
      }
      r
    })
    raw <- str_c(cl$x, collapse = ", ")
    list(P(cl$page[1]), C(raw, \(raw) distinct(rows)))
  })
  do.call(
    taxon,
    c(
      list(name, "species", region = region, S(section)),
      unlist(clauses, recursive = FALSE, use.names = FALSE)
    )
  ) |>
    mutate(
      # a fluted trunk and buttresses are not alternatives
      cq = flora_usually(
        cq,
        value_type == "mode" & trait != "stem_base_form"
      ),
      .by = c(trait, entity_measured)
    )
}
unmapped <- function(w) {
  flora_row(NA, NA, raw = NA) |>
    mutate(notes = flora_unmapped_note(w[1], w[2], w[3]))
}

# chunks the parser cannot read, with their scorers
misprint <- function(organ) paste(organ, "| size | likely misprint, question 1")
by_hand <- list(
  "Climbing or terrestrial shrub or epiphyte" = list(
    k("plant_growth_form", "Climbing shrub", "shrub climber"),
    k(
      "plant_growth_substrate",
      "terrestrial epiphyte",
      "terrestrial epiphyte"
    )
  ),
  "with white hoop marks" = "bark | colour | hoop marks",
  "1.5–4 × 6–12 cm" = misprint("leaf"),
  "2.5–4.5 × 2.5–9.5 cm" = misprint("leaf"),
  # the multiplication sign is a stray mark on the page image
  "11–25.5 4.5–9.5 cm" = lw("leaf", "11--25.5 x 4.5--9.5 cm"),
  "Leaves with slightly recurved margin" = k("leaf_margin_posture"),
  "petioles 0.5–2 cm" = v("petiole_length", "0.5--2 cm"),
  "Inflorescence 4–1.5 cm long" = misprint("inflorescence"),
  "3.5–15 long" = misprint("inflorescence"),
  "with a solitary or a pair of flowers" = list(
    k("inflorescence_type", "solitary", "solitary"),
    n("flowers_per_inflorescence", "1--2")
  ),
  "rarely a sessile 3-flowered cyme" = list(
    k("inflorescence_type"),
    n("flowers_per_inflorescence", "3", q = "rarely")
  ),
  "peduncle nil to 2 cm long" = v("inflorescence_peduncle_length", "to 2 cm"),
  "tiny (only up to 5 mm long)" = v("flower_bracteole_length", "to 5 mm"),
  "creamy white with broad green stripes on the outside" = list(
    k("flower_colour", "creamy white", "white_cream", em = "corolla"),
    "corolla | colour | green stripes"
  ),
  "corolla 2-A mm long" = misprint("corolla"),
  "style very short (less than 0.2 mm)" = v("flower_style_length", "to 0.2 mm"),
  "anthers brown" = k("flower_anther_colour", "brown", "brown"),
  "anthers brownish green" = k(
    "flower_anther_colour",
    "brownish green",
    "brown green"
  ),
  "8–12 cm long" = misprint("fruit"),
  "orange then scarlet" = k(
    "fruit_colour",
    "scarlet",
    "red",
    note = "Orange first, then scarlet: the last colour scored."
  ),
  "ovoid" = k("fruit_shape", q = "rarely"),
  "or obovoid 4–8(–12) × 4–6(–9) mm" = list(
    k("fruit_shape", q = "rarely"),
    lw("fruit", "4--8(--12) x 4--6(--9) mm")
  )
)

descriptions <- read_csv(
  file.path(raw_dir, "description_text.csv"),
  col_types = "ccic"
)
species <- pmap_dfr(
  descriptions,
  \(taxon_name, source_section, printed_page, text) {
    parse_species(taxon_name, source_section, printed_page, text)
  }
)
months <- function(trait, x) {
  \(raw) flora_row(trait, x, flora_calendar(x), raw = raw)
}
maior_ecology <- taxon(
  "Norrisia maior",
  "species",
  region = region,
  P(221),
  S("Ecology"),
  C(
    "Flowering recorded in January and June to August",
    months("flowering_time", "January and June to August")
  ),
  C(
    "fruiting in February and September",
    months("fruiting_time", "February and September")
  )
)

# ---- key lines ----------------------------------------------------------------
# The line of the key that leads to one species described only in the key adds
# what its description lacks; a repeated value is not entered again, and where
# the two disagree the description is scored (#408).
differs <- function(organ, character, own) {
  paste(
    organ,
    character,
    paste("the description has", own, "and is scored"),
    sep = " | "
  )
}
key_lead <- function(name, page, ...) {
  taxon(
    paste("Fagraea", name),
    "species",
    region = region,
    P(page),
    S("Key to Fagraea species (lead)"),
    ...
  )
}
calyx_lobes <- function(x) v("flower_sepal_length", x, em = "calyx lobe")
corolla_tube <- function(x) v("flower_tube_length", x, em = "corolla tube")
leads <- bind_rows(
  key_lead(
    "macroscypha",
    193,
    C(
      "Lateral veins on the lower leaf surface distinct and prominent",
      "leaf veins | venation"
    ),
    C(
      "Flower subtended by an involucre of large bracts",
      "bracts | arrangement"
    ),
    C(
      "Corolla tube inside pale floccose (with loose long hairs) at the middle part",
      "corolla tube | indumentum | inside"
    )
  ),
  key_lead(
    "megalantha",
    193,
    C("Flowers solitary", k("inflorescence_type", "solitary", "solitary")),
    C("Corolla tube 13--14 cm long", corolla_tube("13--14 cm")),
    C("Calyx lobes 3.5--4 cm long", calyx_lobes("3.5--4 cm")),
    C(
      "Leaf blades typically very large, 28--29 x 12--13 cm",
      \(raw) lw("leaf", "28--29 x 12--13 cm")(raw) |> set_q("typically")
    )
  ),
  key_lead(
    "auriculata",
    194,
    C(
      "Flowers 3--5 in a cyme",
      k("inflorescence_type", "cyme", "cyme"),
      n("flowers_per_inflorescence", "3--5")
    ),
    C("Calyx lobes 2.5--3 cm long", calyx_lobes("2.5--3 cm")),
    C(
      "Leaf blades typically smaller, 12--19 x 6--10 cm",
      differs("leaf", "size", "10--20 x 5--8 cm")
    )
  ),
  key_lead(
    "involucrata",
    194,
    C("subtended by an involucre of bracts", "bracts | arrangement"),
    C(
      "Corolla tube inside pale floccose at the middle part",
      "corolla tube | indumentum | inside"
    ),
    C(
      "Inflated upper part of corolla tube bell-shaped",
      "corolla tube | shape | upper part"
    ),
    C(
      "Petiole base auricles large and conspicuous, resembling lobes",
      "petiole base | shape | auricles"
    )
  ),
  key_lead(
    "iliasii",
    194,
    C(
      "Cyme subsessile, the flowers individually subtended by bracts 1--1.5 cm long forming a loose involucre",
      v("flower_bract_length", "1--1.5 cm"),
      "inflorescence | description | subsessile",
      "bracts | arrangement"
    )
  ),
  key_lead(
    "ridleyi",
    195,
    C(
      "Leaves thick-coriaceous, the petioles massive (5--8 mm thick)",
      k("leaf_constitution"),
      v("petiole_width", "5--8 mm")
    ),
    C(
      "Inflorescence with condensed branches",
      "inflorescence branches | description"
    ),
    C("Calyx lobes in flower 10--12 mm long", calyx_lobes("10--12 mm"))
  ),
  key_lead(
    "renae",
    195,
    C(
      "Leaves thin-coriaceous, the petioles slender (2--3 mm thick)",
      k("leaf_constitution"),
      v("petiole_width", "2--3 mm")
    ),
    C(
      "Inflorescence with distinct elongate branches",
      "inflorescence branches | description"
    ),
    C("Calyx lobes in flower 5--8 mm long", calyx_lobes("5--8 mm"))
  ),
  key_lead(
    "kuminii",
    195,
    C(
      "Leaf blades narrowly elliptic",
      differs("leaf", "shape", "narrowly obovate to oblanceolate")
    ),
    C(
      "the apex acute-caudate",
      k("leaf_apex_shape", "acute", "acute"),
      "leaf apex | shape | caudate has no level"
    ),
    C("Petioles longer, 2.2--4 cm long", v("petiole_length", "2.2--4 cm")),
    C(
      "Flowers 1--3, each on a short but distinct and thick pedicel",
      n("flowers_per_inflorescence", "1--3"),
      "pedicel | description"
    ),
    C("involucre bracts typically keeled", "bracts | shape")
  ),
  key_lead(
    "acutibracteata",
    195,
    C(
      "Leaf blades obovate, the apex cuspidate",
      k("leaf_shape"),
      "leaf apex | shape | cuspidate has no level"
    ),
    C("Petioles shorter, 0.5--2 cm long", v("petiole_length", "0.5--2 cm")),
    C(
      "Flowers solitary, the pedicels hidden by the bracts and inconspicuous",
      k("inflorescence_type", "solitary", "solitary"),
      "pedicel | description"
    ),
    C("involucre bracts without distinct keels", "bracts | shape")
  ),
  key_lead(
    "carnosa",
    196,
    C(
      "Corolla tubular to narrowly infundibular (funnel-shaped), the tube 8.5--15 cm long",
      k("flower_shape", "tubular infundibular", "tubulate funnelform"),
      corolla_tube("8.5--15 cm")
    )
  ),
  key_lead(
    "stonei",
    196,
    C(
      "Corolla lobes larger, 3.5--4 cm long, 2--2.5 cm broad",
      v("flower_corolla_lobe_length", "3.5--4 cm", em = "corolla lobe"),
      v("flower_petal_width", "2--2.5 cm", em = "corolla lobe")
    ),
    C("Petioles 1.2--3 cm", v("petiole_length", "1.2--3 cm"))
  ),
  key_lead(
    "splendens",
    196,
    C(
      "Inflorescence a tight cluster of many flowers, the branches condensed and hidden by the flowers themselves (in fruit the axes visible but still short, supporting many fruits)",
      "inflorescence | arrangement"
    )
  ),
  key_lead(
    "tuyukii",
    196,
    C(
      "Leaf apex obtuse-rounded",
      k("leaf_apex_shape", "obtuse rounded", "obtuse rounded")
    ),
    C("Leaves drying black or dark brown", "leaf | colour | when dry")
  ),
  key_lead(
    "havilandii",
    197,
    C(
      "the tube more than twice as long as the lobes",
      "corolla tube | size | relative to the lobes"
    )
  ),
  key_lead(
    "oreophila",
    197,
    C(
      "Leaf blades decurrent to the base of their petioles, which are broadly winged",
      "leaf base | shape | decurrent",
      "petiole | shape | winged"
    ),
    C(
      "Ultimate branches developing broadened, somewhat corky and very short internodes that form a series of coarse cicatrices (bands) along the branches",
      "branches | description"
    )
  ),
  key_lead(
    "rarissima",
    197,
    C(
      "Leaves small, to 9 x 2.5 cm",
      differs("leaf", "size", "4--8.5 x 1.5--2.5 cm")
    ),
    C("the apex caudate", "leaf apex | shape | caudate has no level"),
    C(
      "Corolla tube 18--20 mm long",
      differs("corolla tube", "size", "2--2.5 cm")
    )
  ),
  key_lead(
    "longipetiolata",
    198,
    C(
      "Corolla tube with a base 5--7 mm across, gradually flared upwards",
      "corolla tube | size | width of the base"
    ),
    C(
      "Leaves smaller typically, at most 3 cm wide",
      "leaf | size | a limit, not a measured value"
    )
  ),
  key_lead(
    "oblonga",
    198,
    C("Flower calyx lobes small, 2--4 mm long", calyx_lobes("2--4 mm")),
    C("Leaves narrowly obovate-elliptic to oblong", k("leaf_shape")),
    C(
      "Upper leaf surface parchment-like when dry",
      "leaf | surface | when dry"
    )
  ),
  key_lead(
    "littoralis",
    198,
    C("Flower calyx lobes larger, 7--8 mm long", calyx_lobes("7--8 mm")),
    C("Leaves broadly ovate to elliptic", k("leaf_shape")),
    C(
      "Upper leaf surface coarsely shagreen when dry",
      "leaf | surface | when dry"
    )
  )
)

own <- bind_rows(
  family,
  key_genera,
  fagraea,
  filter(species, str_starts(block, "Fagraea")),
  leads,
  geniostoma,
  filter(species, str_starts(block, "Geniostoma")),
  norrisia,
  filter(species, str_starts(block, "Norrisia")),
  maior_ecology
)

key_species <- descriptions$taxon_name[
  descriptions$source_section == "Description in key"
]
# organs printed as unknown take no family or genus value
unknown <- c(
  "Fagraea dulitensis" = "^(fruit|seed)",
  "Fagraea tuyukii" = "^flower",
  "Fagraea acutibracteata" = "^flower_(shape|colour|petal)"
)
flags <- distinct(own, block, rank) |>
  mutate(
    status = if_else(block %in% key_genera$block, "key annotation", "accepted"),
    flag = case_when(
      status != "accepted" ~
        "Described only in the key to genera: growth form scored, the rest kept unmapped (#333).",
      block == "Fagraea dulitensis" ~
        "Fruit unknown: no fruit or seed value copied down.",
      block == "Fagraea tuyukii" ~
        "Described only in the key to Fagraea species: scored like the numbered species. Flower unknown: no flower value copied down.",
      block == "Fagraea acutibracteata" ~
        "Described only in the key to Fagraea species: scored like the numbered species. Corolla unknown: no corolla value copied down.",
      block %in% key_species ~
        "Described only in the key to Fagraea species: scored like the numbered species."
    )
  ) |>
  bind_rows(tribble(
    ~block                              , ~rank     , ~status          , ~flag                                                                     ,
    "Fagraea sp. A"                     , "species" , "unnamed"        , "Unnamed species in the key to Fagraea species: not scored (question 2)." ,
    "Fagraea volubilis var. volubilis"  , "variety" , "key annotation" , "Described only in a key to varieties: not scored, inherits nothing."     ,
    "Fagraea volubilis var. microcalyx" , "variety" , "key annotation" , "Described only in a key to varieties: not scored, inherits nothing."
  ))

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
copied <- filter(
  copied,
  !str_detect(trait, coalesce(unknown[block], "^$"))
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
