# Run from the repository root: uvr run .github/skills/extract-traits-from-floras-my/scripts/test-flora-parse.R
# Line-end hyphen rejoin (flora_segment.R) and flora_term_level() row priority.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_segment.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

# rejoined only when the joined word is in the vocabulary (Soepadmo_2000 p. 90)
t <- c("leaves coria-", "ceous, elliptic-", "oblong, mar-", "Gin")
out <- flora_unhyphen_lines(t, c("coriaceous", "margin"))
stopifnot(
  out[1] == "leaves coria",
  out[2] == "ceous, elliptic-",
  # next line must start lower case
  out[3] == "oblong, mar-",
  out[4] == "Gin",
  identical(flora_unhyphen_lines("one line-", "linex"), "one line-")
)

# first matching dictionary row wins, as in the old per-row loop
dict <- list(
  leaf_shape = c(
    "elliptic-oblong" = "",
    "elliptic" = "elliptic",
    "oblong" = "oblong"
  )
)
stopifnot(
  flora_term_level("leaf_shape", "elliptic-oblong", dict) == "",
  flora_term_level("leaf_shape", "Elliptic", dict) == "elliptic",
  flora_term_level("leaf_shape", "narrowly_oblong", dict) == "oblong",
  flora_term_level("leaf_shape", "ovate", dict) == ""
)
# place-name abbreviations do not end a sentence (Prance_1995 p. 158)
s <- flora_split_sentences(paste(
  "Endemic to Sabah; recorded from Lahad Datu, Karamuak, Mt. Tawai and",
  "Mt. Silam. Sarawak: Bt. Raya, Sg. Pahang, 4th Div. Kapit. Fruits red."
))
stopifnot(
  length(s) == 3,
  startsWith(s[2], "Sarawak: Bt. Raya, Sg. Pahang, 4th Div. Kapit")
)
# infrageneric rank abbreviations do not end a sentence (Kochummen_2000 p. 187)
s <- flora_split_sentences(paste(
  "Leaves spirally arranged (subgen. Artocarpus) or distichous (subgen.",
  "Pseudojaca), simple. Inflorescences unisexual, in sect. Ficus solitary."
))
stopifnot(length(s) == 2, endsWith(s[1], "simple"))

# flora_cat_rows() keeps a term that a blank row claimed in context, although
# the term alone matches a level (Adema_1996 p. 324)
d <- list(
  flower_colour = c(
    "greenish(?= white)" = "",
    "white" = "white_cream",
    "greenish" = "green"
  )
)
stopifnot(
  flora_cat_rows(
    "flower_colour",
    "creamish or greenish white",
    d
  )$trait_value_clean ==
    "white_cream"
)

# shared dictionary rows
seed <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
clean <- \(x, trait) flora_score_cat(x, trait, seed)$trait_value_clean
stopifnot(
  # "greenish white" is white (Prance_2012 p. 29, Adema_1996 p. 324)
  clean("petals greenish white", "flower_colour") == "white_cream",
  clean("yellowish-white", "flower_colour") == "white_cream",
  clean("greenish yellow", "flower_colour") == "green yellow_orange",
  # resin colour is not bark colour (Kochummen_1995 p. 45)
  clean("grey with black or white resinous gum", "bark_colour") == "grey",
  clean("blackish brown", "bark_colour") == "black brown",
  clean("grey lanate pubescence", "leaf_hairs_adult_leaves") == "hairy",
  clean("arachnoid when young", "stem_hairs") == "hairy"
)

# a "sub" term takes its own sub- level, else the base level (#270)
sub_rows <- flora_cat_rows("leaf_base_shape", "rounded to subcordate", seed)
stopifnot(
  clean("Leaves subopposite", "leaf_phyllotaxis") == "opposite",
  clean("sub-entire", "leaf_margin") == "entire",
  clean("subglaucous below", "leaf_glaucousness") == "subglaucous",
  clean("not subglaucous below", "leaf_glaucousness") == "",
  clean("subcoriaceous", "leaf_constitution") == "coriaceous",
  sub_rows$trait_value == "rounded subcordate",
  sub_rows$trait_value_clean == "rounded cordate",
  flora_term_level("leaf_shape", "suborbicular", seed) == "orbicular",
  # "sub" not meaning "nearly" is left alone
  is.null(flora_score_cat("suberose", "bark_texture", seed))
)

# negation blocks the aril, wing and glaucous rows (Hou_2000, Turner_2014)
stopifnot(
  is.null(flora_cat_rows("dispersal_appendage", "seeds without aril", seed)),
  is.null(flora_cat_rows("dispersal_appendage", "pods not winged", seed)),
  flora_cat_rows(
    "dispersal_appendage",
    "seeds with a red aril",
    seed
  )$trait_value_clean ==
    "aril",
  is.null(flora_cat_rows(
    "leaf_glaucousness",
    "not white or glaucous beneath",
    seed
  )),
  # papery only when stated (Hou_2000 p. 134)
  is.null(flora_cat_rows("bark_texture", "only slightly peeling", seed))
)
# a negated term is not scored (Kochummen_1996 Mangifera, Buchanania), but a
# level that means absence still is; "but" ends the negation
neg <- list(
  stem_base_form = c("buttress" = "buttressed"),
  leaf_base_shape = c(
    "auric[a-z]*" = "auriculate",
    "cuneate" = "cuneate",
    "rounded" = "rounded"
  ),
  stem_hairs = c("glabrous" = "glabrous", "hairy" = "hairy"),
  plant_physical_defence_structures = c("without spines" = "absent")
)
stopifnot(
  is.null(flora_cat_rows("stem_base_form", "tree without buttresses", neg)),
  is.null(flora_cat_rows("leaf_base_shape", "base not auricled", neg)),
  flora_cat_rows(
    "leaf_base_shape",
    "base cuneate, without auricles",
    neg
  )$trait_value_clean ==
    "cuneate",
  flora_cat_rows(
    "leaf_base_shape",
    "base not cuneate but rounded",
    neg
  )$trait_value_clean ==
    "rounded",
  flora_cat_rows(
    "stem_hairs",
    "twigs not hairy and glabrous",
    neg
  )$trait_value_clean ==
    "glabrous",
  flora_cat_rows(
    "plant_physical_defence_structures",
    "stems without spines",
    neg
  )$trait_value_clean ==
    "absent",
  # opt out
  flora_cat_rows(
    "stem_base_form",
    "tree without buttresses",
    neg,
    negation_re = NULL
  )$trait_value_clean ==
    "buttressed"
)
# "with or without X" is not a negation: X is scored with a note (#243,
# Toona ciliata, Mabberley_2007 p. 200); a real negation after it still blocks
wow <- flora_cat_rows("stem_base_form", "with or without buttresses", neg)
stopifnot(
  wow$trait_value_clean == "buttressed",
  str_detect(wow$notes, "with or without"),
  is.na(flora_cat_rows("stem_base_form", "tree with buttresses", neg)$notes),
  is.null(flora_cat_rows(
    "stem_base_form",
    "with or without hairs, not buttressed",
    neg
  )),
  is.null(flora_cat_rows(
    "stem_base_form",
    "with or without hairs and not buttressed",
    neg
  ))
)
# "X or not" varies too; "hardly X" denies X alone (#378)
orn <- flora_cat_rows("stem_base_form", "bole buttressed or not", neg)
stopifnot(
  orn$trait_value_clean == "buttressed",
  str_detect(orn$notes, "'or not'"),
  is.null(flora_cat_rows("leaf_base_shape", "base hardly cuneate", neg)),
  flora_cat_rows(
    "leaf_base_shape",
    "base rounded to barely auriculate",
    neg
  )$trait_value_clean ==
    "rounded",
  flora_cat_rows(
    "stem_hairs",
    "hardly ridged hairy twigs",
    neg
  )$trait_value_clean ==
    "hairy"
)
# flora_grab() and flora_grab_dims() take a dataset's own value regex (#244)
up_to <- str_replace(.flora_dim_part, "to\\\\s", "(?:up )?to\\\\s")
stopifnot(
  flora_grab("trees 20–30 m tall, bole", "(tall|high)\\b") == "20–30 m tall",
  is.na(flora_grab("trees 20–30 m", "(tall|high)\\b")),
  flora_grab("up to 5 cm long", "long", up_to) == "up to 5 cm long",
  flora_grab_dims("fruit 2 × 3 × 4 cm")$parts == c("2", "3", "4"),
  flora_grab_dims("leaves up to 9 × 3 cm", up_to)$raw == "up to 9 × 3 cm",
  is.null(flora_grab_dims("leaves 9 cm"))
)
# a leading "to" applies to both dimensions (Jaman_2020 p. 83)
d1 <- flora_parse_dims("pinnules to 9 × 1.5 cm")
d2 <- flora_parse_dims("5 to 9 × 2 cm")
d3 <- flora_parse_dims("8–10 × 3–4 mm")
stopifnot(
  d1$len$value_type == "maximum",
  d1$len$value == 9,
  d1$wid$value_type == "maximum",
  d1$wid$value == 1.5,
  d2$len$value_type == "mean",
  d2$wid$value_type == "mean",
  identical(d3$len$value_type, c("minimum", "maximum")),
  identical(d3$wid$value, c(3, 4))
)
# U+037E for ";" is a bad glyph (Ashton_2004, TFSS vol. 5)
stopifnot(str_detect("leaves; twigs", .flora_bad_glyph_re))
# a C0 control character for the multiplication sign is a bad glyph
# (Wilkie_2011, TFSS vol. 7 "5–12 \u0001 2–5 cm"); line breaks and tabs are not
stopifnot(
  str_detect("5–12 \u0001 2–5 cm", .flora_bad_glyph_re),
  !str_detect("leaves\n\ttwigs\r", .flora_bad_glyph_re)
)
# "seldom" is a commonness word (Jones_1995 "or seldom herbs")
stopifnot(str_match("or seldom herbs", flora_qual_re)[, 2] == "seldom")
# "more often" is its own commonness word (Jaman_2020 p. 89)
stopifnot(str_match("more often c. 45 cm", flora_qual_re)[, 2] == "more often")
# a full stop with no space ends a sentence (DeWilde_2018 p. 161), but not
# after a capital ("E.glaber")
stopifnot(
  flora_norm("bark pinkish.Twigs grey") == "bark pinkish. Twigs grey",
  flora_norm("as in E.glaber") == "as in E.glaber"
)
# "A rarely B" is "A or rarely B" (Hou_2000, Saraca hullettii p. 165)
stopifnot(
  flora_norm("apex acuminate rarely caudate") ==
    "apex acuminate or rarely caudate",
  flora_norm("acuminate, rarely caudate") == "acuminate, rarely caudate"
)
# "(rarely more)" moves after the keyword (Hou_2000 p. 152)
stopifnot(
  flora_norm("up to 45 m (rarely more) tall") ==
    "up to 45 m tall (rarely more)",
  flora_norm("100 cm (or more) diameter") == "100 cm diameter (or more)"
)
# a figure dash (U+2012) between digits is a range (FPM fern volumes)
stopifnot(
  flora_norm("Lamina (8–)26‒30 × 3.5‒8 cm") == "Lamina (8–)26–30 × 3.5–8 cm"
)
# shared grabber: two or three dimensions (Hou_2000)
g2 <- flora_grab_dims("Leaflets 5–9 × 2–3 cm, glabrous")
g3 <- flora_grab_dims("Pods (4–)6–8 × c. 3 × 0.5 cm")
stopifnot(
  identical(g2$parts, c("5–9", "2–3")),
  g2$unit == "cm",
  length(g3$parts) == 3,
  g3$parts[1] == "(4–)6–8",
  g3$parts[3] == "0.5",
  is.null(flora_grab_dims("Leaves 5 cm long"))
)
# a count takes the commonness word of its chunk (Turner_2014,
# Polyalthia dolichopoda "generally single-flowered, occasionally 2-flowered")
stopifnot(
  flora_count_rows("t", "occasionally 2-flowered", "2")$cq == "occasionally",
  is.na(flora_count_rows("t", "2-flowered", "2")$cq),
  flora_count_rows("t", "generally single-flowered", "1")$cq == "generally",
  # a later word qualifies another value (Adema_1996 p. 273, p. 344)
  all(is.na(flora_count_rows("t", "stamens 8 (rarely fewer)", "8")$cq)),
  all(is.na(flora_count_rows("t", "ovary 2- rarely 3-locular", "2")$cq))
)
# a qualifier carries over the rest of a comma list (Turner_2014 p. 1)
pc <- flora_score_cat(
  "petals mostly green, white or yellow, sometimes orange, red or purple",
  "flower_colour",
  seed
)
stopifnot(
  setequal(pc$cq, c("mostly", "sometimes")),
  str_detect(pc$trait_value_clean[pc$cq == "sometimes"], "purple")
)
# ... but not past a chunk with no term of the trait (Coode_2018), nor to a
# list with no "or" (Kochummen_1995 p. 71)
stopifnot(
  is.na(
    flora_score_cat(
      "Flowers usually bisexual, petals white",
      "flower_colour",
      seed
    )$cq
  ),
  setequal(
    flora_score_cat(
      "base often unequal, rounded to broadly cuneate",
      "leaf_base_shape",
      seed
    )$cq,
    c("often", "usually")
  )
)
# "seemingly" is a hedge (Turner_2014, Polyalthia dolichopoda)
stopifnot(
  is.null(flora_cat_rows("flower_colour", "seemingly darkening to red", seed))
)
# "or more frequently strangler" (Kochummen_2000, Ficus xylophylla p. 317)
stopifnot(
  str_match("or more frequently strangler", flora_qual_re)[, 2] ==
    "more frequently"
)

# month calendars (Kochummen_1996 Ecology; also Adema_1996, DeKok_2023,
# Hou_2000, Kochummen_1995, Kochummen_2000, Soepadmo_2000)
stopifnot(
  flora_calendar("Flowering in March–May and September") == "nnyyynnnynnn",
  flora_calendar("fruiting from November to February") == "yynnnnnnnnyy",
  flora_calendar("Flowering throughout the year") == strrep("y", 12),
  flora_calendar("Flowering Mar.–May, Sept.") == "nnyyynnnynnn",
  is.na(flora_calendar("Flowering not throughout the year")),
  is.na(flora_calendar("Flowering in the wet season")),
  flora_calendar("Flowers in June, fruits in August") == "nnnnnynynnnn",
  # wording from the former local copies (Soepadmo_2000, Kochummen_2000,
  # Hou_2000, Adema_1996)
  flora_calendar("flowering between September and February") == "yynnnnnnyyyy",
  flora_calendar("fruiting all year round") == strrep("y", 12),
  flora_calendar("Flowering year round") == strrep("y", 12),
  flora_calendar("fruiting January-August") == "yyyyyyyynnnn"
)

# "c. a-b" is a range, not a mean of a (Coode_2018 "c. 1.6--1.9 cm long")
stopifnot(
  identical(
    flora_parse_dims("c. 2\u20133 \u00d7 1 cm")$len$value_type,
    c("minimum", "maximum")
  ),
  identical(
    flora_count_rows("t", "c. 4\u20135 flowers", "c. 4\u20135")$value_type,
    c("minimum", "maximum")
  ),
  identical(
    flora_value_rows("t", "c. 2\u20132.5 mm")$value_type,
    c("minimum", "maximum")
  ),
  identical(flora_value_rows("t", "c. 2 mm")$value_type, "mean")
)
# a hyphen between digits is a range dash
stopifnot(flora_norm("4-5 flowers, 2-locular") == "4\u20135 flowers, 2-locular")
# so is a minus sign, U+2212 (Chai_2002 p. 344); not between words
stopifnot(
  flora_norm("sepals 4\u22125, stipels 0.5 \u2212 2 mm") ==
    "sepals 4\u20135, stipels 0.5\u20132 mm",
  flora_norm("elliptic\u2212oblong") == "elliptic\u2212oblong"
)
# a dictionary regex that matches empty text stops, not hangs
stopifnot(inherits(
  try(
    flora_score_cat("petals white", "t", list(t = c("white|" = "white"))),
    silent = TRUE
  ),
  "try-error"
))
# organ labels: the first matching row wins (DeWilde clause parsers)
stopifnot(
  flora_match_organ("and staminal column 2 mm", flora_part_organs) ==
    "staminal column",
  flora_match_organ("blades elliptic", flora_part_organs) == "lamina",
  is.na(flora_match_organ("elliptic", flora_part_organs))
)
# a label-only piece is not a clause; an organ in a comma list is kept (#263)
stopifnot(identical(
  flora_label_only(
    c("Flowers", "Male flowers", "Inflorescence", "twig", "Flowers white"),
    c(
      "Flowers",
      "Male flowers",
      "Inflorescence, twig and petiole pubescent",
      "twig",
      "Flowers white"
    )
  ),
  c(TRUE, TRUE, FALSE, FALSE, FALSE)
))
# size: a dimension pair wins; a diameter is scored as width with a note
s <- flora_size_rows("fruit_length", "fruit_width", "fruit 2–3 × 1 cm")
stopifnot(identical(unique(s$trait), c("fruit_length", "fruit_width")))
s <- flora_size_rows("bud_length", "bud_width", "buds 1–1.5 mm diameter")
stopifnot(
  identical(unique(s$trait), "bud_width"),
  all(grepl("Diameter scored as width", s$notes))
)
# leaf hairs: glabrous only when both surfaces are
cl <- tibble(
  id = 1:2,
  organ = c("upper surface", "lower surface"),
  text = c("upper surface glabrous", "lower surface glabrous")
)
stopifnot(flora_leaf_hairs(cl)$row$trait_value == "glabrous")
stopifnot(is.null(flora_leaf_hairs(cl[1, ])))

# line joins: a hard hyphen after a number, but not before "or" / "to" / a digit
stopifnot(identical(
  flora_line_sep(c(
    "fruit 3–15-",
    "seeded, 4-",
    "or 5-merous, 2-",
    "to 3-locular, elliptic-",
    "oblong, 2-",
    "3 cm"
  )),
  c("", " ", " ", "", " ")
))
# a commonness word before "with" governs only what follows it
seed_dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
cq_of <- \(trait, x) flora_cat_rows(trait, x, seed_dict)$cq
stopifnot(
  is.na(cq_of(
    "leaf_phyllotaxis",
    "leaves opposite-decussate sometimes with dark spots"
  )),
  cq_of("stem_base_form", "bole sometimes with buttresses") == "sometimes",
  cq_of("stem_base_form", "Occasionally with buttresses") == "occasionally",
  # ... and before a size, only the size (Schirarend_1995 p. 308)
  is.na(cq_of("plant_growth_form", "Medium-sized tree rarely to 30 m high"))
)
# "to c. N" is an upper limit, for one size and for both of a pair (Kulip_1995)
stopifnot(
  flora_value_rows("leaf_length", "to c. 40 cm")$value_type == "maximum",
  flora_dim_rows(
    c("leaf_length", "leaf_width"),
    "to c. 5 × 3 cm",
    flora_grab_dims
  )$value_type ==
    "maximum",
  flora_parse_dims("to c. 5 × 3 cm")$len$value_type == "maximum",
  flora_parse_dims("to c. 5 × 3 cm")$wid$value_type == "maximum"
)
# a range printed backwards is not scored; beside a good dimension it stays as
# an unmapped row
stopifnot(
  is.null(flora_value_rows("seed_width", "1.5–1.2 cm")),
  is.null(flora_parse_range("(3–)2–4 mm")),
  # an average outside its range is kept (Ashton_2011 question 6)
  nrow(flora_value_rows("leaf_width", "(2–)c. 16(–7) cm")) == 3,
  nrow(flora_value_rows("seed_width", "(1–)1.2–1.5(–2) cm")) == 4
)
rev_dim <- flora_dim_rows(
  c("seed_length", "seed_width"),
  "seeds 5–6 × 1.5–1.2 cm",
  flora_grab_dims
)
stopifnot(
  identical(rev_dim$trait, c("seed_length", "seed_length", NA)),
  identical(
    rev_dim$notes[3],
    "UNMAPPED: seed | size | range printed with minimum above maximum"
  ),
  is.null(flora_dim_rows(
    c("seed_length", "seed_width"),
    "6–5 × 1.5–1.2 cm",
    flora_grab_dims
  ))
)
# the unit of a count comes from traits.yml
stopifnot(
  all(
    flora_count_rows("seeds_per_fruit", "x", "1–2")$unit == "{count}/{count}"
  ),
  all(flora_count_rows("flower_perianth_merism", "x", "4–5")$unit == "{count}"),
  flora_count_rows(
    "flowers_per_inflorescence",
    "fascicles to 8-flowered",
    "8"
  )$value_type ==
    "maximum",
  flora_count_rows("seeds_per_fruit", "2 to 8-seeded", "8")$value_type == "mean"
)
# round 1 of wave 5 dictionary terms (#294)
lev <- \(trait, x) flora_cat_rows(trait, x, seed_dict)$trait_value_clean
stopifnot(
  lev("flower_petal_fusion", "petals free") == "free",
  is.null(lev(
    "flower_petal_fusion",
    "petals connate with the base of the staminal tube"
  )),
  is.null(lev("bark_colour", "smooth sometimes with white patches")),
  lev("bark_colour", "bark grey") == "grey",
  is.null(lev("leaf_margin", "margin almost entire")),
  is.null(lev("fruit_dehiscence", "splitting at germination")),
  lev("fruit_dehiscence", "splitting into 3 valves") == "dehiscent",
  lev("fruit_shape", "fruits pear-shaped") == "obovoid"
)

# one dimension printed backwards leaves the other (Cheek_2012)
d1 <- flora_parse_dims("25–29 × 2.2–2 mm")
stopifnot(nrow(d1$len) == 2, is.null(d1$wid))

# "more/less than" bounds a single value
vt <- \(x) flora_value_rows("leaf_length", x)$value_type
ct <- \(x) flora_count_rows("flowers_per_inflorescence", x, "30")$value_type
stopifnot(
  vt("more than 5 mm") == "minimum",
  vt("not more than 1 mm") == "maximum",
  vt("less than 0.5 mm") == "maximum",
  vt("no less than 3 mm") == "minimum",
  vt("5 mm") == "mean",
  ct("more than 30 per inflorescence") == "minimum",
  ct("fewer than 30 flowers") == "maximum",
  # "more than 300" does not bound 30
  is.na(.flora_than("more than 300", 30)),
  ct("at least 30 per inflorescence") == "minimum",
  ct("to at least 30 per inflorescence") == "maximum",
  is.na(.flora_than("at least 300", 30))
)

# terms from the wave 5 round 2 families
stopifnot(
  lev("leaf_phyllotaxis", "leaves verticillate") == "whorled",
  is.null(lev("leaf_phyllotaxis", "leaves pseudo-verticillate")),
  is.null(lev("inflorescence_type", "raceme-like")),
  lev("inflorescence_type", "dichasial") == "cyme",
  lev("leaf_apex_shape", "obtusely acuminate") == "acuminate",
  lev("fruit_shape", "falcate") == "curved",
  lev("flower_anther_dehiscence", "opening lengthwise") == "longitudinal_slit",
  lev("seed_colour", "whitish") == "white_cream",
  # not the colour or the shape of the whole organ
  is.null(lev("seed_colour", "white hilar spot")),
  is.null(lev("seed_colour", "producing white latex")),
  is.null(lev("fruit_shape", "round in cross-section")),
  is.null(lev("fruit_shape", "round at base"))
)

# "or more" has no upper limit; "to ... and" covers both sizes (#314)
om <- \(raw, txt) flora_value_rows("fruit_width", raw, cq_text = txt)
stopifnot(
  identical(om("4–6 cm", "4–6(or more) cm diameter")$value_type, "minimum"),
  om("4–6 cm", "4–6(or more) cm diameter")$trait_value == "4",
  om("50 cm", "stipes 50 cm or more")$value_type == "minimum",
  om("100 cm", "100 cm diameter (or more)")$value_type == "minimum",
  om("5 mm", "5 mm or more or less")$value_type == "mean",
  flora_count_rows("seeds_per_fruit", "seeds 5 to more than 100", "5") |>
    pull(value_type) ==
    "minimum",
  om("5 mm", "15 mm or more")$value_type == "mean",
  nrow(om("4–6 cm", "4–6 cm diameter")) == 2,
  flora_count_rows("seeds_per_fruit", "Seeds 8 or more", "8")$value_type ==
    "minimum",
  om("25 cm", "to 15 m tall and 25 cm diameter")$value_type == "maximum",
  om("25 cm", "15 m tall and 25 cm diameter")$value_type == "mean",
  # a font that prints the dash as the multiplication sign
  flora_norm("limb 4×5-lobed") == "limb 4–5-lobed",
  flora_norm("blades 4×5 cm") == "blades 4×5 cm"
)

# terms from the wave 5 round 3 families (#314)
slits <- "flower_anther_dehiscence"
stopifnot(
  lev(slits, "dehiscing by long slits") == "longitudinal_slit",
  lev(slits, "opening by slits") == "short_apical_slits",
  is.null(lev(slits, "ciliate along slits")),
  lev("leaf_lamina_division", "leaves 3-foliolate") == "trifoliate",
  is.null(lev("leaf_lamina_division", "leaves 1–3-foliolate")),
  is.null(lev("leaf_lamina_division", "pinnately veined")),
  is.null(lev("leaf_compoundness", "pinnately veined")),
  lev("plant_growth_form", "climbing shrubs") == "shrub climber",
  lev("leaf_apex_shape", "apex acute to round") == "acute rounded",
  # the tip of the acumen, not the apex
  is.null(lev("leaf_apex_shape", "with round tip")),
  lev("leaf_glaucousness", "not glaucous beneath") == "not_glaucous",
  is.null(lev("leaf_glaucousness", "not white or glaucous")),
  lev("inflorescence_type", "racemose panicle") == "panicle",
  lev("fruit_surface_reflectivity", "dull to shiny") == "dull shiny",
  is.null(lev("fruit_surface_reflectivity", "dull red")),
  is.null(lev("fruit_shape", "not laterally compressed")),
  is.null(lev("flower_colour", "drying reddish")),
  lev("dispersal_appendage", "inappendiculate") == "none",
  # terms of the round 4 families (#319)
  lev("leaf_phenology", "deciduous or semi-deciduous") ==
    "deciduous semi_deciduous",
  lev("seed_shape", "compressed-ellipsoid") == "ellipsoid_flattened",
  is.null(lev("inflorescence_type", "panicle-like")),
  lev("inflorescence_type", "in the axils of fallen leaves") == "axillary",
  is.null(lev("inflorescence_type", "in the axils of bracts")),
  lev("leaf_stipule_presence", "without stipules") == "stipule_absent",
  is.null(lev("flower_ovary_position", "ovary semi-inferior")),
  is.null(lev("flower_scent_production", "without odour")),
  # terms of the wave 6 round 1 families (#338)
  lev("fruit_type", "a berry-like drupe") == "drupe",
  is.null(lev("leaf_base_shape", "nearly auriculate")),
  lev("flower_perianth_symmetry", "radially or bilaterally symmetrical") ==
    "actinomorphic_general zygomorphic",
  lev("flower_ovary_position", "ovary inferior") == "inferior",
  lev("flower_ovary_position", "half-inferior") == "half_inferior",
  lev("flower_anther_dehiscence", "by lengthwise slits") == "longitudinal_slit",
  lev("leaf_lobation", "unlobed or lobed") == "unlobed lobed",
  # fern terms of wave 6 round 2 (#348)
  lev("leaf_phenology", "semi-evergreen") == "semi_deciduous",
  lev("sex_type", "gynodioecious") == "gynodioecious",
  lev("seed_shape", "long-ovoid") == "ovoid_elongated",
  lev("plant_physical_defence_structures", "not spiny") == "absent",
  lev("leaf_shape", "narrowly lanceolate") == "narrowly_lanceolate",
  lev("leaf_shape", "linear-oblanceolate") == "narrowly_oblanceolate",
  lev("leaf_shape", "linear-lanceolate") == "linear lanceolate",
  lev("leaf_shape", "linear-elliptic") == "linear_elliptical",
  lev("leaf_shape", "narrowly triangular-oblong") ==
    "narrowly_triangular oblong",
  lev("leaf_shape", "deltoid to ovate") == "deltate ovate",
  lev("leaf_lamina_division", "deeply pinnately divided") == "pinnatipartite",
  lev("leaf_lamina_division", "entire to pinnatilobed") == "pinnately_lobed",
  is.null(lev("leaf_lamina_division", "pinnately divided")),
  lev("leaf_lamina_division", "3-foliate") == "trifoliate",
  lev("leaf_heterophylly", "strongly dimorphic") == "anisophyllous",
  is.null(lev("leaf_heterophylly", "not or slightly dimorphic")),
  lev("rhizome_form", "short- to long-creeping") ==
    "short_creeping long_creeping",
  lev("plant_growth_substrate", "epiphytic or lithophytic") ==
    "epiphyte lithophyte"
)

# wave 6 round 1 script fixes (#338)
cat_q <- \(trait, x) {
  r <- flora_cat_rows(trait, x, seed_dict)
  set_names(coalesce(r$cq, "-"), r$trait_value_clean)
}
stopifnot(
  # the commoner state is named second (Ilex spicata, Andrews_2002 p. 23)
  identical(
    cat_q("plant_growth_form", "shrub or tree, or more often a climber"),
    c("shrub tree" = "-", climber = "more often")
  ),
  # (Syzygium chloranthum, Ashton_2011), but a rarer state keeps `usually`
  # (Trema tomentosa, Soepadmo_1996)
  identical(
    cat_q("inflorescence_type", "terminal but mostly axillary"),
    c(terminal = "-", axillary = "mostly")
  ),
  identical(
    cat_q("leaf_base_shape", "base cordate, rarely rounded, mostly cuneate"),
    c(cordate = "usually", rounded = "rarely", cuneate = "mostly")
  ),
  # (Gynotroches axillaris, Madani_1995 p. 339)
  identical(
    cat_q("leaf_apex_shape", "apex obtuse but sometimes acute"),
    c(obtuse = "usually", acute = "sometimes")
  ),
  is.null(flora_cat_rows("plant_growth_form", "Probably a shrub", seed_dict)),
  flora_norm("7\u221217 x 2\u22128 cm") == "7\u201317 \u00d7 2\u20138 cm",
  flora_norm("5(\u22126)") == "5(\u20136)",
  flora_norm("(2\u2212)3") == "(2\u2013)3",
  om("20 cm", "Tree to 20 m tall, 20 cm diameter")$value_type == "maximum"
)

# wave 6 round 3 (#350 to #353)
stopifnot(
  # a figure dash before a bracketed extreme (Asplenium normale, Beentje_2020)
  flora_norm("26\u201339(\u201253) pairs") == "26\u201339(\u201353) pairs",
  # two sizes with "by" in one clause (Yao_2015 p. 16)
  flora_norm("30 by 8 mm or 35 by 8 mm") == "30 \u00d7 8 mm or 35 \u00d7 8 mm",
  flora_norm("(2\u2013)3 by (1\u2013)2 cm") ==
    "(2\u2013)3 \u00d7 (1\u2013)2 cm",
  # the closing extreme ends the text (Beentje_2020 p. 206)
  flora_parse_range("12\u201325(\u201332)")$xmax == 32,
  flora_parse_range("12\u201325(\u201332) pairs")$xmax == 32,
  lev("plant_growth_form", "shrubs or undershrubs") == "shrub subshrub",
  lev("leaf_shape", "leaflets crescent-shaped or diamond-shaped") ==
    "falcate rhomboidal",
  lev("leaf_shape", "thread-like") == "filiform",
  lev("leaf_lobation", "not lobed") == "unlobed",
  lev("leaf_base_shape", "auricled") == "auriculate",
  lev("fruit_type", "capsulate") == "capsule",
  lev("inflorescence_type", "axillary umbelliform cymes") == "axillary cyme",
  lev("inflorescence_type", "terminal, umbelliform") == "terminal umbel"
)

cat("ok\n")

# wave 7 follow-up (#363)
s <- flora_split_sentences(
  "Recorded for subfam. Zanonioideae. Seen in Malay. Nat. J. 12 and Curr. Sci. 5."
)
stopifnot(length(s) == 2, endsWith(s[1], "Zanonioideae"))
stopifnot(
  flora_norm("Capsule c. 9 mm diam. Seeds ovoid") ==
    "Capsule c. 9 mm diameter. Seeds ovoid",
  flora_norm("3 mm diam., red") == "3 mm diameter, red"
)
# a rarer state in brackets is an alternative, but not beside a size
aside <- \(x) as.vector(flora_drop_asides(x))
stopifnot(aside("fleshy (sometimes hard in dried specimens)") == "fleshy")
stopifnot(
  aside("pale yellow (rarely white)") == "pale yellow, rarely white",
  aside("trees (rarely more)") == "trees",
  aside("5 cm long (rarely glabrous)") == "5 cm long"
)
infl <- \(x) {
  r <- flora_split_position(flora_cat_rows("inflorescence_type", x, seed))
  r <- arrange(r, trait_value_clean)
  paste(r$trait_value_clean, coalesce(r$cq, "-"))
}
stopifnot(
  identical(
    infl("axillary and rarely terminal cymes"),
    c("axillary -", "cyme -", "terminal rarely")
  ),
  identical(
    infl("axillary and usually also terminal"),
    c("axillary -", "terminal usually")
  )
)
colour <- \(x) flora_cat_rows("flower_colour", x, seed)$trait_value_clean
stopifnot(
  colour("white with a red 'eye'") == "white_cream",
  identical(colour("white with a red eye or pink"), "white_cream pink")
)
stopifnot(
  flora_cat_rows("leaf_shape", "ovate or more rarely elliptic", seed)$cq ==
    c("usually", "rarely")
)
# open-ended numbers, and teeth that are no flowers
one <- \(x, v) flora_count_rows("flowers_per_inflorescence", x, v)$value_type
stopifnot(
  one("10+ florets", "10") == "minimum",
  one("60 to several hundred florets", "60") == "minimum",
  one("10 florets", "10") == "mean",
  flora_value_rows(
    "leaf_length",
    "1.5 mm",
    cq_text = "as small as 1.5 mm"
  )$value_type ==
    "minimum",
  is.null(one("ray florets 2- to 3-dentate", "2")),
  is.null(one("ray florets in 2 rows", "2")),
  one("cymes 3-flowered, bracts 3-lobed", "3") == "mean"
)
stopifnot(
  flora_calendar("September through March") == "yyynnnnnyyyy",
  flora_calendar("every month except February and April") == "ynynyyyyyyyy"
)
hairs <- \(organ, text) {
  flora_leaf_hairs(tibble(
    organ,
    text,
    id = seq_along(text)
  ))$row$trait_value_clean
}
stopifnot(
  hairs("lamina", "upper and lower surface hispid") == "hairy",
  hairs("lamina", "both surfaces glabrous or hairy") == "glabrous hairy",
  hairs("lamina", "glabrous") == "glabrous",
  hairs("lower surface", "lower surface more-or-less hairy") == "hairy",
  # one surface only
  is.null(hairs("upper surface", "upper surface glabrous"))
)
