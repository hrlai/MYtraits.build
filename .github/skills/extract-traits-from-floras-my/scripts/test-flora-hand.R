# Run from the repository root: uvr run .github/skills/extract-traits-from-floras-my/scripts/test-flora-hand.R
# un() rejects labels that flora_unmapped_summary() would group wrongly, and
# flora_unmapped_note() keeps the character to the listed set.
source(".github/skills/extract-traits-from-floras-my/scripts/flora_hand.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")
h <- flora_hand("Genus species", list(p1 = c(1, 1)))
ok <- \(what, notes = "") {
  !inherits(try(h$un("x", what, notes, p = "p1"), silent = TRUE), "try-error")
}
stopifnot(
  ok("inflorescence apex; peltate bracts | colour"),
  ok("leaf | texture | typo repaired"),
  ok("leaf | texture", notes = "detail"),
  !ok("flower | anthesis sequence; pedicel | shape"),
  !ok("a | b | c | d"),
  !ok("stipules absent (negative phrase)"),
  !ok(" | colour")
)
stopifnot(
  identical(
    h$un("x", "leaf | colour", p = "p1")$notes,
    "UNMAPPED: leaf | colour"
  ),
  identical(
    flora_unmapped_note(
      "flowering tuber-branch",
      "length, width, shape (candidate plant_height_reproductive)"
    ),
    paste0(
      "UNMAPPED: flowering tuber-branch | description | length, width, ",
      "shape (candidate plant_height_reproductive)"
    )
  ),
  identical(
    flora_unmapped_note("stipules", "absent (negative phrase)", "x"),
    "UNMAPPED: stipules | presence | absent (negative phrase); x"
  ),
  identical(flora_unmapped_note("fruit", "number"), "UNMAPPED: fruit | count"),
  identical(
    flora_unmapped_note("section", "text", "distribution"),
    "UNMAPPED: section | text | distribution"
  ),
  inherits(try(flora_unmapped_note(NA, "size"), silent = TRUE), "try-error"),
  # an organ noun that qualifies the character is not a second character
  identical(
    flora_unmapped_note("leaves", "midrib relief"),
    "UNMAPPED: leaves | surface | midrib relief"
  ),
  identical(
    flora_unmapped_character(c(
      "domatia presence",
      "lateral vein count / prominence",
      "height at first flowering",
      "veins",
      "length, lobes"
    )),
    c("presence", "count", "size", "venation", "description")
  ),
  identical(
    flora_character_of(c(
      "to 5 mm long, hairy",
      "applanate, hairy",
      "red-brown",
      "reduced to bract-like structures",
      "paired",
      "5-merous"
    )),
    c(
      "size",
      "indumentum",
      "colour",
      "description",
      "description",
      "count"
    )
  ),
  identical(flora_usually(c(NA, "rarely")), c("usually", "rarely")),
  identical(flora_usually(c(NA, "rarely"), FALSE), c(NA, "rarely")),
  identical(flora_usually(c(NA, "often")), c(NA, "often")),
  # a scalar character keeps one detail per row
  identical(
    flora_unmapped_note("x", "description", c("a", "b")),
    c("UNMAPPED: x | description | a", "UNMAPPED: x | description | b")
  ),
  identical(flora_unmapped_note(character(0), "description", "a"), character(0))
)
# specimen numbers and cited years go; counts and ranges stay
stopifnot(
  !str_detect(
    flora_strip_specimens(c(
      "Label on Stone 5623 records",
      "(Corner SFN 29996)",
      "(fide Ng FRI 5646)",
      "in Beentje et al. 75761",
      "Corner (1978) yellow"
    )),
    "\\d"
  ),
  identical(
    flora_strip_specimens(c(
      "Leaves 13--27 per crown",
      "Syncarps 1--2",
      "spikes 7"
    )),
    c("Leaves 13--27 per crown", "Syncarps 1--2", "spikes 7")
  ),
  # the known limit (shortcut in flora_assemble.R)
  identical(flora_strip_specimens("Leaves 120 per crown"), " per crown")
)
stopifnot(
  identical(
    flora_vein_count_note(
      c(
        "UNMAPPED: lateral veins | venation",
        "UNMAPPED: lateral veins | venation | x",
        "UNMAPPED: lateral veins | venation",
        "UNMAPPED: midrib | venation",
        "UNMAPPED: lateral veins | venation",
        "UNMAPPED: lateral veins | venation",
        "UNMAPPED: basal veins | venation",
        "UNMAPPED: leaf veins | venation",
        "UNMAPPED: basal veins | venation",
        "UNMAPPED: leaf veins | venation",
        NA
      ),
      c(
        "lateral veins (6--)8--12 pairs",
        "lateral veins 7--20 per side",
        "lateral veins 1--2(--4) cm apart",
        "midrib raised, lateral veins 4--5 on either side",
        "lateral veins looping and joining near the margin",
        "with 8 lateral veins",
        "basal veins 6--7",
        "with 15--44 parallel veins in each half",
        "basal veins reaching up to 2/3 the length of the blade",
        "every 2nd vein ending in a marginal tooth",
        "5 pairs"
      )
    ),
    c(
      "UNMAPPED: lateral veins | count",
      "UNMAPPED: lateral veins | count | x",
      "UNMAPPED: lateral veins | venation",
      "UNMAPPED: midrib | venation",
      "UNMAPPED: lateral veins | venation",
      "UNMAPPED: lateral veins | count",
      "UNMAPPED: basal veins | count",
      "UNMAPPED: leaf veins | count",
      "UNMAPPED: basal veins | venation",
      "UNMAPPED: leaf veins | venation",
      NA
    )
  )
)
# clause-by-clause scripts (Phoon_2012): scorers bound to a dictionary
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
g <- taxon(
  "Galearia",
  "genus",
  P(340),
  C("petals 5, free", petal_fusion("free", "free")),
  C("leaves 6--13 x 3--7 cm", lw("leaf", "6--13 x 3--7 cm")),
  C("disc absent", "disc | presence")
)
# an open upper end gives the minimum; a scorer that reads nothing stops
stopifnot(
  n("flower_fertile_stamens_count", "12 to many")("x")$value_type == "minimum",
  n("flower_fertile_stamens_count", "5--many")("x")$value_type == "minimum",
  n("flower_fertile_stamens_count", "to 7")("x")$value_type == "maximum",
  v("wood_density", "495--610 kg/m3")("x")$unit == "kg/m3",
  inherits(try(v("leaf_length", "up to 7")("x"), silent = TRUE), "try-error"),
  inherits(try(lw("leaf", "5 x 3")("x"), silent = TRUE), "try-error")
)
stopifnot(
  "flower_petal_fusion" %in% g$trait,
  sum(g$trait %in% c("leaf_length", "leaf_width")) == 4,
  any(str_detect(g$notes, "^UNMAPPED: disc \\| presence"), na.rm = TRUE),
  # a term the dictionary does not know stops the script
  inherits(
    try(
      taxon("A", "genus", P(1), C("xyz", k("leaf_shape"))),
      silent = TRUE
    ),
    "try-error"
  )
)
cat("test-flora-hand: ok\n")
