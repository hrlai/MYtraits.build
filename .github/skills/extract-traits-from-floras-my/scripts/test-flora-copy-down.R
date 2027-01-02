# Run from the repository root: uvr run .github/skills/extract-traits-from-floras-my/scripts/test-flora-copy-down.R
# flora_copy_down() keeps entity_measured (male / female) values apart.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")
h <- tibble(
  block = "G",
  rank = "genus",
  value_type = "mode",
  cq = NA_character_,
  trait = "inflorescence_position",
  trait_value = c("axillary", "terminal"),
  trait_value_clean = c("axillary", "terminal"),
  trait_value_raw = trait_value,
  entity_measured = c("male inflorescence", "female inflorescence"),
  pdf_page = 1,
  printed_page = 1
)
own <- tibble(
  block = c("s1", "s2"),
  trait = "inflorescence_position",
  trait_value_clean = "axillary",
  entity_measured = "male inflorescence"
)
mem <- tibble(block = c("s1", "s2", "s3"), genus = "G", group = NA)
out <- flora_copy_down(h, own, mem)
stopifnot(
  nrow(out) == 4,
  all(
    out$trait_value_clean[out$entity_measured == "male inflorescence"] ==
      "axillary"
  ),
  all(
    out$trait_value_clean[out$entity_measured == "female inflorescence"] ==
      "terminal"
  ),
  setequal(out$block[out$entity_measured == "male inflorescence"], "s3")
)
# no entity_measured anywhere: same as before
h2 <- mutate(h[1, ], entity_measured = NA_character_)
own2 <- mutate(own, entity_measured = NA_character_)
o2 <- flora_copy_down(h2, own2, mem)
stopifnot(nrow(o2) == 1, o2$block == "s3")
# a statement naming an unscored alternative is not copied (Adema_1996)
h3 <- mutate(h2, trait_value_raw = "base symmetric or slightly axillary")
o3 <- flora_copy_down(h3, own2, mem)
stopifnot(nrow(o3) == 0, attr(o3, "rejected")$reason == "alternative")
stopifnot(
  .flora_names_alt("introrse or latero-introrse", "introrse"),
  !.flora_names_alt(
    "Leaves imparipinnate or paripinnate",
    "imparipinnate paripinnate"
  ),
  !.flora_names_alt(
    "Leaves pari- or imparipinnate",
    "paripinnate imparipinnate"
  ),
  !.flora_names_alt("Dioecious shrubs or trees", "dioecious"),
  !.flora_names_alt("Fruit a straight or twisted capsule", "capsule"),
  .flora_names_alt("thyrsoid or corymbose", "corymb"),
  !.flora_names_alt("base slightly to strongly asymmetric", "asymmetric"),
  # (Parris_2010 p. 188)
  !.flora_names_alt("Stipes winged to base", "winged")
)
# a cited statement keeps its source (Lecanopteris, Hovenkamp_2013)
stopifnot(
  flora_copy_down(mutate(h2, source_id = "A_1968"), own2, mem)$source_id ==
    "A_1968",
  "source_id" %notin% names(o2)
)
o4 <- flora_copy_down(
  mutate(h2, trait_value_raw = "axillary (Hydrocleys)"),
  own2,
  mem
)
stopifnot(nrow(o4) == 0)
# ... also after "in" (Rhizophoraceae, Madani_1995 p. 321); "many" that ends its
# phrase is a count ("ovules many", Fagraea, Wong_1996 p. 191)
stopifnot(
  map_int(
    c("axillary (in Rhizophora)", "axillary, ovules many", "axillary in many"),
    \(x) nrow(flora_copy_down(mutate(h2, trait_value_raw = x), own2, mem))
  ) ==
    c(0, 1, 0)
)
# ... but not when it names the taxon described (Duabanga, Bojo_1995 p. 443)
stopifnot(
  nrow(flora_copy_down(
    mutate(h2, block = "Duabanga", trait_value_raw = "axillary (in Duabanga)"),
    own2,
    mutate(mem, genus = "Duabanga")
  )) ==
    1
)
# "many" scopes a statement, but not as a count ("1(-many)-seeded nuts",
# Ashton_2004)
stopifnot(
  nrow(flora_copy_down(
    mutate(h2, trait_value_raw = "axillary in many species"),
    own2,
    mem
  )) ==
    0,
  nrow(flora_copy_down(
    mutate(h2, trait_value_raw = "axillary, 1(–many)-flowered"),
    own2,
    mem
  )) ==
    1,
  nrow(flora_copy_down(
    mutate(h2, trait_value_raw = "axillary, 1-many-flowered"),
    own2,
    mem
  )) ==
    1,
  nrow(flora_copy_down(
    mutate(h2, trait_value_raw = "axillary, few- to many-branched"),
    own2,
    mem
  )) ==
    1,
  # a number after "to" is not an alternative (Eurycoma, Kulip_1995 p. 431)
  nrow(flora_copy_down(
    mutate(h2, trait_value_raw = "axillary, to 5 per branch"),
    own2,
    mem
  )) ==
    1,
  nrow(flora_copy_down(
    mutate(h2, trait_value_raw = "axillary in most species"),
    own2,
    mem
  )) ==
    0,
  nrow(flora_copy_down(
    mutate(h2, trait_value_raw = "axillary, at most 2 cm"),
    own2,
    mem
  )) ==
    1
)
# one printed term mapped to two levels: copied only with single_term
# (Jaman_2020 "Scaly tree ferns"), and only when members agree on all levels
h5 <- mutate(
  h2,
  trait = "plant_growth_form",
  trait_value = "tree_ferns",
  trait_value_clean = "fern palmoid",
  trait_value_raw = "Scaly tree ferns"
)
own5 <- tibble(
  block = "s1",
  trait = "plant_growth_form",
  trait_value_clean = "fern palmoid",
  entity_measured = NA_character_
)
stopifnot(
  nrow(flora_copy_down(h5, own5, mem)) == 0,
  setequal(
    flora_copy_down(mutate(h5, single_term = TRUE), own5, mem)$block,
    c("s2", "s3")
  ),
  nrow(flora_copy_down(
    mutate(h5, single_term = TRUE),
    mutate(own5, trait_value_clean = "fern"),
    mem
  )) ==
    0
)
# a more specific rank that states the trait blocks a less specific one, even
# when its own row is rejected (Castanopsis, Soepadmo_2000)
h6 <- tibble(
  block = c("F", "G"),
  rank = c("family", "genus"),
  value_type = "mode",
  cq = NA_character_,
  trait = "leaf_arrangement",
  trait_value = c("spiral", "spiral distichous"),
  trait_value_clean = trait_value,
  trait_value_raw = c("spirally arranged", "spirally arranged or distichous"),
  entity_measured = NA_character_,
  pdf_page = 1,
  printed_page = 1
)
own6 <- tibble(
  block = "s1",
  trait = "leaf_arrangement",
  trait_value_clean = "spiral distichous",
  entity_measured = NA_character_
)
mem6 <- tibble(
  block = c("s1", "s2", "x1"),
  genus = c("G", "G", "H"),
  group = NA
)
o6 <- flora_copy_down(h6, own6, mem6)
stopifnot(nrow(o6) == 1, o6$block == "x1", o6$rank_scored_from == "family")
# a comma list ending in "or" with two rows of the trait is alternatives
# (Soepadmo_2000 family "spirally arranged, distichous (...) or crowded"),
# counting a row the caller kept out of higher_rows
pt <- "Leaves spirally arranged, distichous (a few species) or crowded"
h7 <- mutate(h6[1, ], piece_text = pt)
own7 <- bind_rows(
  mutate(
    h7,
    trait_value = "distichous",
    trait_value_clean = "distichous",
    trait_value_raw = "distichous (a few species)"
  ),
  tibble(
    block = "s1",
    trait = "leaf_arrangement",
    trait_value_clean = "spiral",
    entity_measured = NA_character_
  )
)
mem7 <- tibble(block = c("s1", "s2"), genus = "G", group = NA)
o7 <- flora_copy_down(h7, own7, mem7)
stopifnot(nrow(o7) == 0, "alternative" %in% attr(o7, "rejected")$reason)
# one row only, or no "or": copied as before ("Leaves simple, entire,
# alternate or opposite" for leaf_compoundness)
stopifnot(
  nrow(flora_copy_down(h7, own7[2, ], mem7)) == 1,
  nrow(flora_copy_down(
    mutate(h7, piece_text = "Leaves spiral, distichous"),
    own7,
    mem7
  )) ==
    1
)
# piece_qualified bars a row, which still states the trait for its rank
# (Kochummen_2000 "Bark generally greyish, smooth")
h8 <- bind_rows(
  mutate(h6[1, ], block = "F"),
  mutate(h6[1, ], block = "G", rank = "genus", piece_qualified = TRUE)
)
o8 <- flora_copy_down(h8, own6[0, ], mem6)
stopifnot(identical(sort(o8$block), "x1"))
# flora_inherit_infraspecific() passes on mapped rows only (Ashton_2004)
sp <- tibble(
  block = "S",
  rank = "species",
  trait = c("leaf_shape", NA),
  trait_value = c("ovate", "Leaves odd"),
  notes = NA_character_
)
inh <- flora_inherit_infraspecific(
  sp,
  tibble(
    block = c("S", "S var. b"),
    species = "S",
    rank = c("species", "variety")
  )
)
stopifnot(nrow(inh) == 1, inh$trait == "leaf_shape", inh$block == "S var. b")
# flora_merge_duplicate_keys(): shared keys merge words; a single row keeps a
# repeated word (Jutta_2012).
m <- tibble(
  taxon_name = c("A", "A", "B"),
  trait = "t",
  value_type = "mode",
  trait_value = c("yellow", "orange", "cracks in the rock in"),
  trait_value_clean = trait_value,
  trait_value_raw = trait_value
)
mm <- flora_merge_duplicate_keys(m)
stopifnot(
  mm$trait_value[mm$taxon_name == "A"] == "yellow orange",
  mm$trait_value[mm$taxon_name == "B"] == "cracks in the rock in"
)

# flora_collector() keeps rows in order and skips NULL and empty tables.
acc <- flora_collector()
acc$add(tibble(x = 1))
acc$add(NULL)
acc$add(tibble(x = numeric()))
(\() acc$add(tibble(x = 2)))()
stopifnot(identical(bind_rows(acc$rows())$x, c(1, 2)))

# flower_colour_detailed twin of each flower_colour row (#270)
# "leaves opposite, rarely subopposite": the rarely row adds no level, so the
# usually row is copied; a rarely row with another level stops it (#273)
piece <- "leaves opposite, rarely subopposite or partially in 3s"
h9 <- tibble(
  block = "G",
  rank = "genus",
  value_type = "mode",
  cq = c("usually", "rarely"),
  trait = "leaf_phyllotaxis",
  trait_value = c("opposite", "subopposite"),
  trait_value_clean = "opposite",
  trait_value_raw = c("leaves opposite", "rarely subopposite"),
  entity_measured = NA_character_,
  piece_text = piece,
  pdf_page = 1,
  printed_page = 1
)
own9 <- tibble(
  block = "s1",
  trait = "leaf_phyllotaxis",
  trait_value_clean = "opposite",
  entity_measured = NA_character_
)
o9 <- flora_copy_down(h9, own9, mem)
stopifnot(
  setequal(o9$block, c("s2", "s3")),
  all(o9$trait_value_clean == "opposite"),
  all(o9$trait_value_raw == "leaves opposite")
)
h10 <- mutate(h9, trait_value_clean = c("opposite", "alternate"))
stopifnot(
  nrow(flora_copy_down(h10, own9, mem)) == 0,
  # a printed "usually" with no sibling row stays qualified
  nrow(flora_copy_down(h9[1, ], own9, mem)) == 0,
  # two unqualified clauses of one level in a comma list ending in "or" still
  # count as alternatives: their wording may name an unscored one (Madhuca,
  # Chai_2002: "anthers extrorse, laterally or extrorsely dehiscent")
  nrow(flora_copy_down(
    mutate(
      h9,
      cq = NA_character_,
      trait_value_raw = c("leaves opposite", "in pseudowhorls or opposite")
    ),
    own9,
    mem
  )) ==
    0
)
# "without tendrils or thorns" denies both; "with or without" is a choice
stopifnot(
  !.flora_names_alt("without tendrils or thorns", "without thorns"),
  !.flora_names_alt("without or with aerial roots", "nothing")
)
# inflorescence_type: position and kind are tested and copied apart
infl <- \(value, raw) {
  tibble(
    block = "G",
    rank = "genus",
    value_type = "mode",
    cq = NA_character_,
    trait = "inflorescence_type",
    trait_value = value,
    trait_value_clean = value,
    trait_value_raw = raw,
    piece_text = raw,
    entity_measured = NA_character_,
    pdf_page = 1,
    printed_page = 1
  )
}
own_infl <- tibble(
  block = "s1",
  trait = c("inflorescence_type", NA),
  trait_value = c("terminal", NA),
  trait_value_clean = c("terminal", NA),
  trait_value_raw = c("terminal", "leaves 4 cm"),
  entity_measured = NA_character_,
  notes = NA_character_
)
i1 <- flora_copy_down(
  infl("axillary raceme", "axillary racemes"),
  own_infl,
  mem
)
stopifnot(
  # s1 states another position: only the kind is copied, to every species
  all(i1$trait == "inflorescence_type"),
  all(i1$trait_value_clean == "raceme"),
  setequal(i1$block, mem$block)
)
i2 <- flora_copy_down(
  infl("axillary raceme", "axillary racemes"),
  own_infl[0, ],
  mem
)
i3 <- flora_copy_down(
  infl("solitary axillary raceme", "solitary or in axillary racemes"),
  own_infl[0, ],
  mem
)
# "cauliflorous" has no level, but it is another position
i4 <- flora_copy_down(
  infl("axillary raceme", "axillary racemes"),
  mutate(own_infl[2, ], trait_value_raw = "inflorescences cauliflorous"),
  mem
)
# the "elsewhere" clause has no entity label, the genus statement has one
i5 <- flora_copy_down(
  mutate(infl("axillary", "axillary"), entity_measured = "inflorescence"),
  mutate(own_infl[2, ], trait_value_raw = "inflorescences cauliflorous"),
  mem
)
# "on branches" of another character does not count
i8 <- flora_copy_down(
  infl("axillary", "axillary"),
  mutate(own_infl[2, ], trait_value_raw = "epiphytic on branches"),
  mem
)
# three kinds are alternatives; a conditional position is no statement
i6 <- flora_copy_down(
  bind_rows(
    infl("axillary", "inflorescences axillary"),
    infl("panicle", "paniculate"),
    infl("raceme", "racemose")
  ),
  own_infl[0, ],
  mem
)
i7 <- flora_copy_down(
  infl("axillary", "singly if axillary"),
  own_infl[0, ],
  mem
)
stopifnot(
  nrow(i5) == 0,
  nrow(i8) == nrow(mem),
  all(i6$trait_value_clean == "axillary"),
  nrow(i6) == nrow(mem),
  nrow(i7) == 0
)
stopifnot(
  "axillary" %in% unlist(str_split(i2$trait_value_clean, " ")),
  "raceme" %in% unlist(str_split(i2$trait_value_clean, " ")),
  nrow(i3) == 0,
  all(i4$trait_value_clean == "raceme")
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")
fc <- tibble(
  taxon_name = c("A", "A", "B"),
  trait = c("flower_colour", "leaf_shape", "flower_colour"),
  trait_value = c("cream pinkish", "ovate", "blue_purple"),
  trait_value_clean = c("white_cream pink", "ovate", "blue_purple"),
  trait_value_raw = c("petals cream to pinkish", "ovate", "deep purple-blue")
)
tw <- flora_colour_detailed(fc)
stopifnot(
  identical(
    tw$trait,
    c(
      "flower_colour",
      "flower_colour_detailed",
      "leaf_shape",
      "flower_colour",
      "flower_colour_detailed"
    )
  ),
  identical(tw$trait_value_clean[2], "cream pink"),
  # a coarse level as the term is read from the raw text (Hughes_2013)
  identical(tw$trait_value_clean[5], "purple blue")
)
# "yellow white" is two terms, "greenish_white" is one (#314)
tw <- flora_colour_detailed(mutate(
  fc[1:2, ],
  trait = "flower_colour",
  trait_value = c("yellow white", "greenish_white yellow")
))
stopifnot(
  identical(tw$trait_value_clean[c(2, 4)], c("yellow white", "white yellow"))
)

# flora_drop_redundant_ranks() stops on a source it cannot rank
stopifnot(inherits(
  try(
    flora_drop_redundant_ranks(tibble(rank_scored_from = "subfamily")),
    silent = TRUE
  ),
  "try-error"
))

# flora_copy_genus_facts(): silent species of the genus only, several levels
# kept as one value; not qualified, family or other traits
gf <- tibble(
  taxon_name = c("Fam", "Ga", "Ga", "Ga", "Ga b", "Ga c", "Gd e", "Ga x"),
  taxon_rank = c("family", rep("genus", 3), rep("species", 4)),
  rank_scored_from = NA_character_,
  commonness_qualifier = c(NA, NA, "generally", rep(NA, 5)),
  trait = c(
    "dispersers",
    "dispersers",
    "flowering_time",
    "leaf_shape",
    "leaf_shape",
    "dispersers",
    "leaf_shape",
    "leaf_shape"
  ),
  trait_value_clean = c("wind", "birds bats", "y", "o", "o", "wind", "o", "o"),
  notes = "n"
)
gc <- flora_copy_genus_facts(gf, c("Ga b", "Ga c", "Gd e"))
stopifnot(
  nrow(gc) == nrow(gf) + 1,
  gc$taxon_name[9] == "Ga b",
  gc$taxon_rank[9] == "species",
  gc$rank_scored_from[9] == "genus",
  gc$trait_value_clean[9] == "birds bats"
)

# a hedged value ("probably axillary") is never copied and keeps its hedge
hedged <- mutate(gf, scoring_certainty = "probably")
stopifnot(
  nrow(flora_copy_down(
    mutate(h2, scoring_certainty = "probably"),
    own2,
    mem
  )) ==
    0,
  nrow(flora_copy_genus_facts(hedged, "Ga b")) == nrow(gf),
  nrow(flora_merge_duplicate_keys(tibble(
    taxon_name = "Ga b",
    trait = "pollination_syndrome",
    scoring_certainty = c(NA, "probably"),
    trait_value = c("entomophily", "ornithophily"),
    trait_value_raw = trait_value,
    value_type = "mode"
  ))) ==
    2,
  "scoring_certainty" %in% flora_trait_data_cols
)

# flora_vein_hairs_on(): the part of the adult leaf, midrib or veins, that a
# clause calls hairy
vh <- \(x, organ = "leaves") !is.na(flora_vein_hairs_on(x, organ))
stopifnot(identical(
  flora_vein_hairs_on(
    c(
      "hairy on midrib",
      "hairy on the lateral veins",
      "hairy on mid-vein",
      "midrib raised, hairy on midrib and nerves",
      "midrib raised, veins hairy",
      "prominent and hairy beneath",
      "and veins below puberulent",
      "hairs on the veins and blade",
      "hairy"
    ),
    c(rep("leaves", 5), "midrib", "midrib", "leaves", "leaves")
  ),
  c(
    "midrib",
    "veins",
    "midrib",
    "midrib and veins",
    "veins",
    "midrib",
    "midrib and veins",
    "veins and blade",
    NA
  )
))
stopifnot(
  vh("glabrous except for the hairy midrib and lateral veins"),
  vh("prominent and hairy beneath", "midrib"),
  vh("hairs on the midrib and sometimes on the lateral veins"),
  vh("greyish brown or brown and sparsely puberulous on the midrib"),
  !vh("prominent and hairy beneath"),
  !vh("glabrous or hairy on midrib"),
  !vh("sometimes hairy on midrib"),
  !vh("hairy on midrib when young"),
  !vh("with hairy domatia in the axils of lateral veins"),
  !vh("applanate above to sunken", "midrib"),
  !vh("with dense indumentum like that of the twigs", "midrib")
)

# flora_vein_hairs(): a midrib clause gives a value, turns glabrous into hairy,
# is inherited, and leaves a leaf already scored hairy alone. A taxon with no
# scored row, or an infraspecific taxon that inherits nothing, stays as it is.
vr <- tribble(
  ~taxon_name    , ~taxon_rank  , ~trait                    , ~trait_value_raw       , ~notes                                  ,
  "A a"          , "species"    , NA                        , "hairy on midrib"      , "UNMAPPED: leaves | indumentum"         ,
  "A a"          , "species"    , "leaf_length"             , "5 cm"                 , NA                                      ,
  "A a subsp. x" , "subspecies" , "leaf_length"             , "5 cm"                 , NA                                      ,
  "A a subsp. y" , "subspecies" , "leaf_length"             , "6 cm"                 , NA                                      ,
  "A b"          , "species"    , "leaf_hairs_adult_leaves" , "glabrous"             , NA                                      ,
  "A b"          , "species"    , NA                        , "midrib hairy"         , "UNMAPPED: leaflet midrib | indumentum" ,
  "A c"          , "species"    , "leaf_hairs_adult_leaves" , "hairy below"          , NA                                      ,
  "A c"          , "species"    , NA                        , "midrib hairy"         , "UNMAPPED: midrib | indumentum"         ,
  "A d"          , "species"    , NA                        , "papery, veins hairy"  , "UNMAPPED: lamina | texture"            ,
  "A d"          , "species"    , "leaf_length"             , "5 cm"                 , NA                                      ,
  "A e"          , "species"    , "leaf_hairs_adult_leaves" , "hairy on veins below" , NA                                      ,
  "A f"          , "species"    , "leaf_length"             , "5 cm"                 , NA                                      ,
  "A f"          , "species"    , NA                        , "hairy on midrib"      , "UNMAPPED: leaves | indumentum"         ,
  "A f"          , "species"    , NA                        , "or glabrescent"       , "UNMAPPED: leaves | indumentum"         ,
  "A sp. 1"      , "species"    , NA                        , "hairy on midrib"      , "UNMAPPED: leaves | indumentum"
) |>
  mutate(
    trait_value = case_when(
      trait == "leaf_length" ~ "5",
      !is.na(trait) ~ str_extract(trait_value_raw, "glabrous|hairy")
    ),
    trait_value_clean = trait_value,
    value_type = "mode",
    rank_scored_from = if_else(taxon_name == "A a subsp. x", "species", NA),
    commonness_qualifier = NA_character_,
    entity_measured = NA_character_,
    source_section = "Description"
  )
vo <- flora_vein_hairs(vr)
vl <- filter(vo, trait == "leaf_hairs_adult_leaves")
stopifnot(
  identical(
    vl$taxon_name,
    c("A a", "A a subsp. x", "A b", "A c", "A d", "A e")
  ),
  all(vl$trait_value_clean == "hairy"),
  identical(vl$rank_scored_from[1:3], c(NA, "species", NA)),
  vl$trait_value_raw[3] == "glabrous | midrib hairy",
  identical(
    str_match(vl$notes, "^Hairs stated on the (.*?)\\.")[, 2],
    c("midrib", "midrib", "midrib", NA, "veins", "veins")
  ),
  # used clauses go; one beside "hairy", noted for its texture, or with hairs
  # that are lost, stays
  identical(
    vo$taxon_name[is.na(vo$trait)],
    c("A c", "A d", "A f", "A f", "A sp. 1")
  ),
  identical(names(vo), names(vr))
)

# "to and" offers no choice (Aristolochia, Yao_2015 p. 7)
stopifnot(
  !.flora_names_alt("adnate to and merged with style column", "adnate"),
  .flora_names_alt("adnate to free", "adnate")
)
cat("ok\n")

# three states over two traits (Rauvolfioideae, Middleton_2011_2 p. 14): the one
# arrangement is not copied; two arrangements of one phyllotaxis still are
arr <- tibble(
  block = "Fam",
  rank = "family",
  trait = c("leaf_phyllotaxis", "leaf_arrangement"),
  trait_value_raw = "leaves opposite or in whorls or spirally arranged",
  trait_value = c("opposite whorls", "spirally"),
  trait_value_clean = c("opposite whorled", "spiral"),
  value_type = "mode",
  cq = NA_character_,
  entity_measured = NA_character_,
  pdf_page = 1L,
  printed_page = 1L
)
none <- arr[0, ]
arr_members <- tibble(
  block = "Aus bus",
  genus = "Aus",
  group = NA_character_,
  species = "Aus bus",
  rank = "species"
)
out <- flora_copy_down(arr, none, arr_members)
stopifnot("leaf_arrangement" %notin% out$trait)

# the hyphen of a count is no range (Gynostemma, DeWilde_2012 p. 81)
fin <- flora_finalise(
  tibble(
    taxon_name = "Aus bus",
    trait = NA_character_,
    value_type = NA_character_,
    notes = NA_character_,
    source_section = "Description",
    printed_page = 1L,
    trait_value = NA_character_,
    trait_value_raw = c("3- or 5- (or 7-)foliolate", "(4\u2013)5-7 cm")
  ),
  list()
)
stopifnot(
  identical(fin$trait_value_raw, c("3- or 5- (or 7-)foliolate", "(4--)5--7 cm"))
)

# a taxon described only in a key under a described species gives no values, its
# text stays; a variety that carries the species description keeps its rows
key <- tibble(
  taxon_name = c(
    "Aus bus",
    "Aus bus var. cus",
    "Aus bus var. cus",
    "Aus dus var. eus"
  ),
  taxon_rank = c("species", "variety", "variety", "variety"),
  rank_scored_from = c(NA, NA, "species", NA),
  trait = "leaf_shape",
  trait_value_raw = c("ovate", "leaves linear", "ovate", "oblong"),
  trait_value = c("ovate", "linear", "ovate", "oblong"),
  source_section = c(
    "Description",
    "Key to varieties",
    "Description",
    "Description"
  ),
  notes = NA_character_
)
out <- flora_unscore_key_taxa(key)
stopifnot(
  identical(
    out$taxon_name[!is.na(out$trait)],
    c("Aus bus", "Aus dus var. eus")
  ),
  identical(out$trait_value_raw[is.na(out$trait)], "leaves linear"),
  out$source_section[is.na(out$trait)] == "Infraspecific annotation"
)

# a trunk diameter says that no height is stated, unless the text or a note does
dia <- flora_finalise(
  tibble(
    taxon_name = "Aus bus",
    trait = "stem_diameter",
    value_type = "maximum",
    notes = NA_character_,
    source_section = "Description",
    printed_page = 1L,
    trait_value = "30",
    trait_value_raw = c(
      "30 cm diameter; bole fluted, tapering at base",
      "to 30 cm diameter at base"
    )
  ),
  list()
)
stopifnot(
  identical(
    dia$notes,
    c("Trunk diameter; no height of measurement stated.", NA)
  )
)
# pattern and crowding of the leaves are two characters: the genus "spiral" goes
# to a species "crowded" at the twig ends (Nyssa javanica, Yii_1995_2 p. 255;
# user, 2027-01-01), a genus "crowded" not to a species "spiral"
row <- function(trait, value, raw, ...) {
  tibble(
    block = "G",
    rank = "genus",
    value_type = "mode",
    cq = NA_character_,
    trait = trait,
    trait_value = value,
    trait_value_clean = value,
    trait_value_raw = raw,
    entity_measured = NA_character_,
    pdf_page = 1,
    printed_page = 1,
    ...
  )
}
said <- function(block, trait, value, raw, entity = NA_character_) {
  tibble(
    block = block,
    trait = trait,
    trait_value = value,
    trait_value_clean = value,
    trait_value_raw = raw,
    entity_measured = entity,
    notes = NA_character_
  )
}
mem <- tibble(block = c("s1", "s2"), genus = "G", group = NA)
leaf <- "leaf_arrangement"
cr <- said("s1", leaf, "crowded", "crowded toward the end of the twigs")
o <- flora_copy_down(row(leaf, "spiral", "spirally arranged"), cr, mem)
stopifnot(nrow(o) == 2, all(o$trait == leaf), all(o$trait_value == "spiral"))
sp <- said("s1", leaf, "spiral", "spirally arranged")
o <- flora_copy_down(row(leaf, "crowded", "crowded at the tips"), sp, mem)
stopifnot(nrow(o) == 0)
o <- flora_copy_down(row(leaf, "crowded", "crowded at the tips"), cr, mem)
stopifnot(o$block == "s2", o$trait_value_clean == "crowded")
o <- flora_copy_down(
  row(leaf, "spiral crowded", "spirally arranged or crowded"),
  cr,
  mem
)
stopifnot(nrow(o) == 0)
# a clause that starts with "or" is an alternative to the clause before it
# (Scaevola, Wong_1995_4 pp. 213-214); two clauses without "or" are not
two <- row(
  "flower_ovary_position",
  c("inferior", "half_inferior"),
  c("Ovary inferior", "or semi-inferior")
)
none <- said("s1", "leaf_shape", "ovate", "ovate")
stopifnot(
  nrow(flora_copy_down(two, none, mem)) == 0,
  nrow(flora_copy_down(
    mutate(two, trait_value_raw = c("Ovary inferior", "semi-inferior")),
    none,
    mem
  )) ==
    4
)
# nothing is copied for an organ that the species text calls unknown
# (Pittosporum linearifolium, Sugau_1995 p. 300)
ovary <- two[1, ]
na <- NA_character_
unk <- \(raw) flora_copy_down(ovary, said("s1", na, na, raw), mem)$block
stopifnot(
  identical(unk("Flowers unknown"), "s2"),
  identical(unk("Inflorescences axillary, flowers not known"), "s2"),
  identical(unk("Inflorescences and flowers unknown"), "s2"),
  # the other organ, the other sex, or only a part unknown: still copied
  length(unk("Fruits unknown")) == 2,
  length(unk("Female flowers not seen")) == 2,
  length(unk("Mature flowers unknown")) == 2,
  length(unk("flowers not seen in entirety")) == 2
)
male <- mutate(ovary, entity_measured = "male flower")
stopifnot(
  flora_copy_down(
    male,
    said("s1", na, na, "Male flowers unknown"),
    mem
  )$block ==
    "s2",
  nrow(flora_copy_down(
    male,
    said("s1", na, na, "Female flowers unknown"),
    mem
  )) ==
    2
)
# flowering months are no flower trait
stopifnot(
  nrow(flora_copy_down(
    row("flowering_cues", "rainfall", "after rain"),
    said("s1", na, na, "Flowers unknown"),
    mem
  )) ==
    2
)
# young bark of the species stops the genus bark, and the other way round
# (Acer laurinum, Noorsiha_1995 p. 3; Agathis, Yii_1995 pp. 27, 29)
bark <- row("bark_texture", "smooth", "Smooth bark")
own <- said("s1", "bark_texture", "smooth", "initially smooth", "young bark")
stopifnot(
  flora_copy_down(bark, own, mem)$block == "s2",
  flora_copy_down(
    mutate(bark, entity_measured = "mature bark"),
    mutate(own, entity_measured = NA_character_),
    mem
  )$block ==
    "s2",
  nrow(flora_copy_down(
    bark,
    mutate(own, entity_measured = "inner bark"),
    mem
  )) ==
    2
)
# a shape or a place is no choice (Octomeles, CampbellGasis_1995 p. 210;
# Clethra, Berhaman_1995_3 p. 181), "free or adnate to" is
stopifnot(
  !.flora_names_alt("female: sepals joined to form a tube", "joined"),
  !.flora_names_alt("filaments adnate to the corolla at base", "adnate"),
  .flora_names_alt("filaments free or adnate to the corolla", "adnate"),
  .flora_names_alt("glabrous to hairy", "hairy")
)
# "spirally" is the term itself, not an adverb to skip (Rutaceae, Jones_1995
# p. 351)
stopifnot(
  .flora_names_alt("alternate or spirally arranged", "spiral"),
  .flora_names_alt("distichous or spirally arranged", "spiral"),
  !.flora_names_alt("Leaves spirally arranged", "spiral")
)
