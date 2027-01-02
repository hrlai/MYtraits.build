# Assembly steps shared by every FPM / TFSS family: higher-rank copy-down,
# species -> infraspecific inheritance, duplicate-key merge, final column
# order, and the trait_data.csv -> data.csv step.
#
# Use: source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")
# Run from the repository root. This script loads flora_parse.R because
# flora_finalise() uses its text-normalisation helpers.
#
# Row tables use the column names of the family parsers:
#   block, rank, trait, trait_value, trait_value_clean, value_type, unit, cq
#   (commonness qualifier), entity_measured, trait_value_raw, pdf_page,
#   printed_page, notes, population_region, form
# `rank` is one of family, genus, infrageneric_group, species, subspecies,
# variety, informal_form.

suppressPackageStartupMessages(library(tidyverse))
# The project .Rprofile attaches traits.build (and so dplyr) before stats, so
# stats::filter and stats::lag would otherwise mask the dplyr verbs.
filter <- dplyr::filter
lag <- dplyr::lag
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")

# Row collector for a scorer whose nested helpers add rows: `acc$add(r)` keeps
# `r` when it has rows, and `acc$rows()` returns them in order. The list lives
# in an environment made here, so no helper needs `<<-`.
flora_collector <- function() {
  acc <- new.env(parent = emptyenv())
  acc$rows <- list()
  list(
    add = function(r) {
      if (!is.null(r) && nrow(r)) {
        acc$rows[[length(acc$rows) + 1]] <- r
      }
      invisible(NULL)
    },
    rows = function() acc$rows
  )
}

# Standard order of columns in raw/trait_data.csv (all three FPM datasets).
# `scoring_certainty` is optional: only in datasets that score a hedged claim.
flora_trait_data_cols <- c(
  "taxon_name",
  "taxon_rank",
  "entity_type",
  "rank_scored_from",
  "commonness_qualifier",
  "scoring_certainty",
  "population_region",
  "form",
  "entity_measured",
  "trait",
  "in_traits.yml",
  "trait_value_raw",
  "trait_value",
  "trait_value_clean",
  "value_type",
  "unit",
  "source_section",
  "pdf_page",
  "printed_page",
  "notes",
  "source_id"
)

# members: one row per scored taxon with columns
#   block, genus, group (NA when none), species (the parent species for an
#   infraspecific taxon, else itself), rank
# Built from the treatment's own group paragraphs and headings, never guessed.

.flora_members_of <- function(members, b, r) {
  switch(
    r,
    family = members$block,
    genus = members$block[members$genus %in% b],
    infrageneric_group = members$block[members$group %in% b],
    character()
  )
}

# TRUE when the clause joins a scored source word by "or" / "to" to a word that
# is not itself scored ("symmetric or slightly oblique", "introrse or
# latero-introrse"). A word counts as scored when it starts with a scored term
# ("corymbose" for "corymb"), and a hyphen prefix counts when a scored word
# starts with it ("pari-" for "paripinnate"). An adverb between is skipped
# (not "spirally": "alternate or spirally arranged", Rutaceae, Jones_1995),
# and an adverb range ("slightly to strongly asymmetric") is one term. Words joined only to each
# other ("imparipinnate or paripinnate", both scored) are not alternatives.
# Comma lists ("spirally arranged, distichous (...) or crowded") are caught
# by flora_copy_down() from the `piece_text` column, not here.
# shortcut: a comma list with only one scored chunk ("flat, terete or
# triquetrous" scored flat) is not caught, because commas also separate
# characters; read the copy-down table, or score the chunks that are
# alternatives so the piece has two rows of the trait.
.flora_names_alt <- function(raw, value) {
  words <- str_split_1(str_to_lower(coalesce(value, "")), "\\s+")
  pairs <- str_match_all(
    # "without tendrils or thorns" denies both; it offers no choice
    # (Anacolosa and Strombosia, Phoon_2012 pp. 301, 320)
    str_remove_all(
      str_to_lower(raw),
      paste0(
        "\\b(without|lacking|neither|no) [[:alnum:]-]+ n?or (?!with)[[:alnum:]-]+|",
        # an extent, not a choice: "winged to base" (Parris_2010 p. 188);
        # "adnate to and merged with" (Aristolochia, Yao_2015 p. 7)
        "\\bto ((the )?(base|apex|wing)|and)\\b|",
        # a shape or a place, not a choice: "sepals joined to form a tube"
        # (Octomeles, CampbellGasis_1995 p. 210), "filaments adnate to the
        # corolla" (Clethra, Berhaman_1995_3 p. 181)
        "\\bto form\\b|(?<=\\b(adnate|joined|fused|united) )to(?= (the|an?)\\b)"
      )
    ),
    # not a number: "a nut, to 5 per flower" (Eurycoma, Kulip_1995 p. 431)
    "([[:alnum:]-]+),?\\s+(?:or|to)\\s+(?!\\d+ )(?:(?!spirally)[a-z]+ly\\s+)?([[:alnum:]-]+)"
  )[[1]]
  pairs <- pairs[!str_detect(pairs[, 2], "(?<!spiral)ly$"), , drop = FALSE]
  if (!nrow(pairs)) {
    return(FALSE)
  }
  words <- words[words != ""]
  scored <- \(w) {
    map_lgl(w, \(x) {
      any(startsWith(x, words)) ||
        (str_ends(x, "-") && any(startsWith(words, str_remove(x, "-$"))))
    })
  }
  any(xor(scored(pairs[, 2]), scored(pairs[, 3])))
}

# `inflorescence_type` holds two characters: the position (axillary, terminal)
# and the kind (raceme, cyme, solitary, ...). "Axillary racemes" (Anacolosa,
# Phoon_2012) states one of each, not two alternatives. flora_copy_down() tests
# and copies them apart, under two temporary trait names.
.flora_infl_split <- function(d) {
  part <- function(name, drop_re) {
    d |>
      mutate(.row = row_number()) |>
      filter(trait %in% "inflorescence_type") |>
      mutate(
        trait = paste0("inflorescence_type@", name),
        # a blank value states no level for either part
        .blank = trait_value_clean %in% c("", NA),
        across(
          c(trait_value, trait_value_clean),
          \(x) str_squish(str_remove_all(x, drop_re))
        )
      ) |>
      filter(.blank | trait_value_clean != "")
  }
  d |>
    mutate(.row = row_number()) |>
    filter(trait %notin% "inflorescence_type") |>
    bind_rows(
      part("position", "(?<!\\S)(?!\\S*(axil|terminal))\\S+"),
      part("kind", "\\S*(axil|terminal)\\S*")
    ) |>
    arrange(.row) |>
    select(-any_of(c(".row", ".blank")))
}
# A position with no level contradicts a copied one, so the taxon counts as
# scoring another position.
.flora_infl_elsewhere_re <- paste0(
  "(?i)(cauli|rami)flor|(supra|extra|infra)-?axillary|leaf-opposed|",
  "pseudo-?terminal|\\b(on|from) (the )?(trunk|bole|branches|leafless|",
  "old(er)? (branch|twig|wood|stem))|\\b(below|behind) the leaves\\b"
)

# `leaf_arrangement` holds two characters too: the pattern (spiral, distichous,
# ...) and the crowding (crowded, clustered). A species "crowded toward the end
# of the twigs" still has the "spirally arranged" leaves of its genus (Nyssa
# javanica, Yii_1995_2 p. 255; user, 2027-01-01), so flora_copy_down() tests
# and copies the pattern apart. Crowding stays under the plain name, where any
# arrangement of the species' own stops it; flora_copy_down() drops the plain
# twin of a pattern row.
.flora_leaf_split <- function(d) {
  crowding <- "\\S*(crowded|clustered)\\S*"
  pattern <- d |>
    filter(trait %in% "leaf_arrangement") |>
    mutate(
      trait = "leaf_arrangement@pattern",
      .blank = trait_value_clean %in% c("", NA),
      across(
        any_of(c("trait_value", "trait_value_clean")),
        \(x) str_squish(str_remove_all(x, crowding))
      )
    ) |>
    filter(.blank | trait_value_clean != "") |>
    select(-.blank)
  bind_rows(pattern, d)
}

# Organs that the species text calls unknown: "Inflorescences and flowers
# unknown" (Ashton_2004), "Female flowers not seen". Not "mature fruits
# unknown" or "fruits not seen in entirety", where a part was seen.
# One row per block, organ and sex (NA when the text names none).
.flora_unknown_organs <- function(own_rows) {
  organ <- "(?:inflorescences?|flowers?|infructescences?|fruits?|seeds?)"
  sex <- "(?:(?:male|female|pistillate|staminate) )"
  own_rows |>
    distinct(block, trait_value_raw) |>
    mutate(
      said = str_extract(
        str_to_lower(trait_value_raw),
        paste0(
          "(?:^|(?<=[.,;] ))(?:",
          sex,
          "?(?:and ",
          sex,
          ")?",
          organ,
          "(?: and | & |, )?)+ ",
          "(?:are )?(?:unknown|not (?:yet )?(?:known|seen))\\b(?! in entirety)"
        )
      )
    ) |>
    filter(!is.na(said)) |>
    transmute(
      block,
      organ = str_extract_all(
        said,
        "inflorescence|flower|infructescence|fruit|seed"
      ),
      sex = case_when(
        str_detect(said, "\\b(male|staminate)\\b") &
          str_detect(said, "female|pistillate") ~ NA,
        str_detect(said, "female|pistillate") ~ "female",
        str_detect(said, "\\b(male|staminate)\\b") ~ "male"
      )
    ) |>
    unnest(organ) |>
    distinct()
}

# Copy an unqualified categorical value from a family / genus / group
# description to member taxa that are silent on the trait. Rules (user rules,
# written down in the notes and used by Coode_2018, Lim_2010 and Yao_2010):
#   - only value_type == "mode", no commonness word, exactly one mapped level,
#     except a `usually` row whose qualified siblings in the block add no
#     level ("leaves opposite, rarely subopposite": both `opposite`; #273),
#     unless the row has single_term = TRUE: one printed term mapped to
#     several levels ("tree ferns" -> fern palmoid; Jaman_2020), whose
#     levels must then all be scored by every member that scores the trait;
#   - the statement names exactly one term, counting terms with no level:
#     "symmetric or slightly oblique" is not "all oblique" (.flora_names_alt);
#   - drop statements scoped to some members ("most", "many", "in some") or
#     naming a genus in brackets ("(Hydrocleys)", "(in Rhizophora)"), unless
#     it is the taxon described ("(in Duabanga)", Bojo_1995 p. 443);
#   - never numbers; never a "sometimes" or "often" statement from genus level;
#   - copy only if every member that scores the trait itself includes the level;
#   - entity_measured (e.g. male / female flowers) is part of the trait: test
#     and copy each entity separately, so male and female values never mix;
#   - when several ranks state the trait, only the most specific rank
#     (group > genus > family) is copied, even when its row failed a rule
#     above; then nothing is copied (Castanopsis, Soepadmo_2000);
#   - two values are alternatives when the clause of one starts with "or"
#     ("Ovary inferior | or semi-inferior", Scaevola, Wong_1995_4 p. 213;
#     "Germination epigeal | or hypogeal", Vatica, Ashton_2004);
#   - nothing on an organ goes to a species whose text calls it unknown
#     (.flora_unknown_organs());
#   - the bark of a species' own, young or mature, stops the genus bark of
#     any age (Acer laurinum, Noorsiha_1995 p. 3; Agathis, Yii_1995 p. 27).
# Optional columns of higher_rows, filled by the parser:
#   source_id        the work a statement is cited from (Holttum 1968 for
#                    Lecanopteris, Hovenkamp_2013); copied with the value;
#   piece_qualified  TRUE when a commonness word earlier in the piece
#                    qualifies the row ("Bark generally greyish, smooth":
#                    smooth; Kochummen_2000); not copied;
#   piece_text       the ";" piece the row came from. Two or more rows of one
#                    trait from a piece holding a comma list that ends in
#                    "or" are alternatives ("spirally arranged, distichous
#                    (...) or crowded", Soepadmo_2000); none is copied.
#                    The position and the kind of `inflorescence_type` are
#                    tested apart (.flora_infl_split()): "Inflorescences
#                    axillary, cymose, ... or capitate" (Streblus,
#                    Kochummen_2000) copies axillary only.
# Rows barred by either still state the trait for the rank rule above.
# Returns the copied rows plus attr(, "rejected"): higher-rank rows that failed
# the agreement test (reason "agreement") or name an alternative term
# (reason "alternative"), to be read in the QA step.
flora_copy_down <- function(higher_rows, own_rows, members) {
  if ("inflorescence_type" %in% higher_rows$trait) {
    higher_rows <- .flora_infl_split(higher_rows)
    # the clause has no level, so often no entity label: it counts for each.
    # Not "epiphytic on branches" (Nepenthes sanguinea, Cheek_2012)
    elsewhere <- own_rows |>
      filter(
        str_detect(trait_value_raw, .flora_infl_elsewhere_re),
        str_detect(
          paste(trait, notes, trait_value_raw),
          "(?i)flor|flower|fruct|fruit|sycon|syncarp"
        )
      ) |>
      distinct(block) |>
      expand_grid(entity_measured = unique(higher_rows$entity_measured)) |>
      mutate(
        trait = "inflorescence_type@position",
        trait_value_clean = "(elsewhere)"
      )
    own_rows <- bind_rows(.flora_infl_split(own_rows), elsewhere)
  }
  unknown <- if ("trait_value_raw" %in% names(own_rows)) {
    .flora_unknown_organs(own_rows)
  }
  if ("leaf_arrangement" %in% higher_rows$trait) {
    higher_rows <- .flora_leaf_split(higher_rows)
    own_rows <- .flora_leaf_split(own_rows)
  }
  if ("single_term" %notin% names(higher_rows)) {
    higher_rows$single_term <- FALSE
  }
  if ("piece_qualified" %notin% names(higher_rows)) {
    higher_rows$piece_qualified <- FALSE
  }
  # a hedged value is never copied, but still states the trait
  if ("scoring_certainty" %in% names(higher_rows)) {
    higher_rows$piece_qualified <- higher_rows$piece_qualified |
      !is.na(higher_rows$scoring_certainty)
  }
  if ("piece_text" %notin% names(higher_rows)) {
    higher_rows$piece_text <- NA_character_
  }
  has_source <- "source_id" %in% names(higher_rows)
  if (!has_source) {
    higher_rows$source_id <- NA_character_
  }
  # A qualified row that adds no level is no alternative ("leaves opposite,
  # rarely subopposite": `usually` + `rarely`, both `opposite`; Syzygium,
  # Ashton_2011, #273): the `usually` row then counts as unqualified.
  same_level <- higher_rows |>
    filter(!is.na(trait), value_type == "mode") |>
    summarise(
      .one_level = n_distinct(coalesce(trait_value_clean, "")) == 1 &
        n_distinct(coalesce(cq, "")) > 1,
      # Values of two clauses are alternatives when one clause starts with
      # "or". Two positions or two kinds of inflorescence always are ("paniculate,
      # racemose, or spike-like", Cynometra, Hou_2000)
      .two_infl = (str_detect(first(trait), "^inflorescence_type@") |
        any(str_detect(trait_value_raw, "(?i)^or\\b"))) &
        n_distinct(setdiff(trait_value_clean, c("", NA))) > 1,
      .by = c(block, trait, entity_measured)
    )
  higher_rows <- higher_rows |>
    left_join(same_level, by = c("block", "trait", "entity_measured")) |>
    mutate(
      cq = if_else(
        cq %in% "usually" & coalesce(.one_level, FALSE),
        NA_character_,
        cq
      )
    )
  # rows of one trait from one comma-list piece, counted over every row
  # scored from it (own_rows can hold rows the caller kept out of
  # higher_rows, such as statements naming a genus). The qualified rows of a
  # one-level block above are not counted; unqualified clauses are, as their
  # wording may name an unscored alternative ("laterally or extrorsely
  # dehiscent", Madhuca, Chai_2002)
  list_rows <- bind_rows(
    higher_rows |>
      filter(!(coalesce(.one_level, FALSE) & !is.na(cq))) |>
      select(block, trait, entity_measured, piece_text, trait_value_raw),
    if ("piece_text" %in% names(own_rows)) {
      own_rows |>
        select(block, trait, entity_measured, piece_text, trait_value_raw)
    }
  ) |>
    # pattern and crowding of the leaves count together
    mutate(trait = str_remove(trait, "@pattern$")) |>
    filter(
      !is.na(trait),
      !is.na(piece_text),
      str_detect(piece_text, ",[^,]*\\bor\\b")
    ) |>
    distinct() |>
    count(block, trait, entity_measured, piece_text, name = "n_rows") |>
    filter(n_rows > 1)
  higher_rows$.one_level <- NULL
  in_list <- higher_rows |>
    mutate(trait = str_remove(trait, "@pattern$")) |>
    left_join(
      list_rows,
      by = c("block", "trait", "entity_measured", "piece_text")
    ) |>
    pull(n_rows) |>
    (\(n) !is.na(n))()
  higher <- higher_rows |>
    mutate(.in_list = in_list | coalesce(.two_infl, FALSE)) |>
    filter(
      !coalesce(piece_qualified, FALSE),
      rank %in% c("family", "genus", "infrageneric_group"),
      value_type == "mode",
      is.na(cq),
      !is.na(trait_value_clean),
      trait_value_clean != "",
      !str_detect(trait_value_clean, " ") | coalesce(single_term, FALSE),
      # "many" as a count ("1(-many)-seeded nuts", Ashton_2004; "few- to
      # many-branched", Pereira_1996 p. 135) and "at most" as a limit
      # ("appendage at most 1½x the length", Vatica) do not scope the statement;
      # "many" that ends its phrase is a count too ("ovules many", Fagraea,
      # Wong_1996 p. 191), but not in "in many"
      !str_detect(
        trait_value_raw,
        paste0(
          "\\b(in some|in many|(?<!at )most|some species|",
          "(?<![(\\x{2013}-])many(?!-|\\s*([,;.)]|$)))\\b"
        )
      ),
      !str_detect(
        str_remove_all(trait_value_raw, fixed(paste0("(in ", block, ")"))),
        "\\((in )?[A-Z][a-z]+\\)"
      )
    )
  alt <- map2_lgl(
    higher$trait_value_raw,
    higher$trait_value,
    .flora_names_alt
  ) |
    higher$.in_list |
    # "solitary or in axillary racemes": axillary goes with the racemes only;
    # "singly if axillary, doubly if terminal" (Shorea, Ashton_2004)
    (higher$trait == "inflorescence_type@position" &
      str_detect(
        higher$trait_value_raw,
        "(?i)\\b(or|if)\\b.*\\b(axil|terminal)"
      ))
  # "Leaves opposite or in whorls or spirally arranged" (Rauvolfioideae,
  # Middleton_2011_2 p. 14): `spiral` in leaf_arrangement is one of three
  # states, the others being in leaf_phyllotaxis. "Spiral or distichous" has
  # one phyllotaxis (alternate) and two arrangements, so it is not meant here
  two_phyllotaxes <- higher_rows |>
    filter(trait %in% "leaf_phyllotaxis") |>
    summarise(
      n = n_distinct(unlist(str_split(trait_value_clean, " "))),
      .by = block
    ) |>
    filter(n > 1)
  alt <- alt |
    (str_detect(higher$trait, "^leaf_arrangement") &
      higher$block %in% two_phyllotaxes$block &
      str_detect(higher$trait_value_raw, "\\bor\\b"))
  # "spirally arranged or crowded" offers a choice, "spiral, crowded" does not
  alt <- alt |
    (higher$trait == "leaf_arrangement@pattern" &
      str_detect(
        higher$trait_value_raw,
        paste0(
          "(?i)(arranged|spiral\\w*|distichous|decussate),? or (\\w+ )?",
          "(crowded|clustered)|(crowded|clustered)[^,;]* or ",
          "(spiral|distichous|decussate)"
        )
      ))
  higher$.in_list <- NULL
  alt_rejected <- higher[alt, ] |>
    transmute(
      from = block,
      from_rank = rank,
      trait,
      entity_measured,
      value = trait_value_clean,
      ok = FALSE,
      reason = "alternative"
    )
  higher <- higher[!alt, ]
  tests <- pmap_dfr(higher, \(...) {
    h <- list(...)
    mem <- .flora_members_of(members, h$block, h$rank)
    scored <- own_rows |>
      filter(
        block %in% mem,
        trait == h$trait,
        coalesce(entity_measured, "") == coalesce(h$entity_measured, "")
      )
    lv <- str_split_1(h$trait_value_clean, " ")
    ok <- all(map_lgl(
      split(scored$trait_value_clean, scored$block),
      \(v) all(map_lgl(lv, \(l) any(str_detect(v, paste0("\\b", l, "\\b")))))
    ))
    silent <- setdiff(mem, unique(scored$block))
    if (str_starts(h$trait, "bark_")) {
      aged <- own_rows |>
        filter(
          trait == h$trait,
          str_detect(
            paste(entity_measured, h$entity_measured),
            "young|old|mature"
          )
        )
      silent <- setdiff(silent, aged$block)
    }
    tibble(
      from = h$block,
      from_rank = h$rank,
      trait = h$trait,
      entity_measured = h$entity_measured,
      value = h$trait_value_clean,
      ok = ok,
      copied_to = list(
        if (ok) silent else character()
      )
    )
  })
  if (!nrow(tests)) {
    tests <- tibble(
      from = character(),
      from_rank = character(),
      trait = character(),
      entity_measured = character(),
      value = character(),
      ok = logical(),
      copied_to = list()
    )
  }
  rejected <- tests |>
    filter(!ok) |>
    select(-copied_to) |>
    mutate(reason = "agreement") |>
    bind_rows(alt_rejected)
  src <- higher |>
    transmute(
      from = block,
      from_rank = rank,
      trait,
      value = trait_value_clean,
      trait_value,
      trait_value_raw,
      entity_measured,
      pdf_page,
      printed_page,
      source_id
    ) |>
    distinct(from, from_rank, trait, entity_measured, value, .keep_all = TRUE)
  # Most specific rank that states the trait for each member, counting rows
  # rejected above: a genus "spiral or distichous" stops the family "spiral"
  # (Castanopsis, Soepadmo_2000).
  stated <- higher_rows |>
    filter(rank %in% c("family", "genus", "infrageneric_group")) |>
    distinct(from = block, rank, trait, entity_measured) |>
    mutate(
      block = map2(from, rank, \(b, r) .flora_members_of(members, b, r))
    ) |>
    unnest(block) |>
    mutate(lvl = match(rank, c("infrageneric_group", "genus", "family"))) |>
    summarise(
      lvl = min(lvl),
      .by = c(block, trait, entity_measured)
    )
  copied <- tests |>
    filter(ok) |>
    unnest(copied_to) |>
    rename(block = copied_to) |>
    left_join(
      src,
      by = c("from", "from_rank", "trait", "entity_measured", "value")
    ) |>
    mutate(
      lvl = match(from_rank, c("infrageneric_group", "genus", "family"))
    ) |>
    inner_join(
      stated,
      by = c("block", "trait", "entity_measured", "lvl")
    ) |>
    transmute(
      block,
      trait,
      cq = NA_character_,
      trait_value,
      trait_value_clean = value,
      value_type = "mode",
      unit = NA_character_,
      trait_value_raw,
      entity_measured,
      notes = paste0("Copied from the ", from, " description."),
      pdf_page,
      printed_page,
      rank_scored_from = recode(
        from_rank,
        infrageneric_group = "species_group"
      ),
      source_section = paste(
        recode(
          from_rank,
          family = "Family",
          genus = "Genus",
          infrageneric_group = "Group"
        ),
        "description"
      ),
      source_id
    )
  if (!has_source) {
    copied$source_id <- NULL
  }
  for (i in seq_len(NROW(unknown))) {
    u <- unknown[i, ]
    copied <- copied |>
      filter(
        !(block == u$block &
          str_starts(trait, paste0(u$organ, "_")) &
          (is.na(u$sex) |
            str_detect(coalesce(entity_measured, ""), paste0("^", u$sex))))
      )
  }
  copied <- copied |>
    filter(
      trait != "leaf_arrangement" |
        str_detect(trait_value_clean, "crowded|clustered")
    ) |>
    mutate(trait = str_remove(trait, "@.*$"))
  rejected <- rejected |>
    mutate(trait = str_remove(trait, "@.*$")) |>
    distinct()
  attr(copied, "rejected") <- rejected
  copied
}

# Season and seed dispersers that the flora states for a whole genus ("Seeds
# are dispersed by frugivorous birds", Sterculia, Wilkie_2011) go to each of
# `taxa` in that genus with no row of its own for the trait (user,
# 2026-12-27). Unlike flora_copy_down(), several levels are one value here.
# Qualified, hedged and family statements are not copied. `d` has the
# trait_data.csv columns; leave out of `taxa` what the text excepts, such as
# species with "Fruits unknown".
flora_copy_genus_facts <- function(d, taxa) {
  facts <- d |>
    filter(
      taxon_rank == "genus",
      trait %in%
        c(
          "dispersers",
          "dispersal_syndrome",
          "flowering_time",
          "fruiting_time"
        ),
      is.na(commonness_qualifier),
      if_all(any_of("scoring_certainty"), is.na)
    ) |>
    mutate(
      genus = taxon_name,
      rank_scored_from = "genus",
      notes = paste0("Copied from the ", genus, " statement."),
      taxon_name = NULL,
      taxon_rank = NULL
    )
  copied <- d |>
    filter(taxon_name %in% taxa) |>
    distinct(taxon_name, taxon_rank) |>
    mutate(genus = word(taxon_name, 1)) |>
    inner_join(facts, by = "genus", relationship = "many-to-many") |>
    anti_join(d, by = c("taxon_name", "trait")) |>
    select(-genus)
  bind_rows(d, copied)
}

# An infraspecific taxon (subsp., var., informal form) silent on a trait
# inherits its species' own values (rank_scored_from = "species"). Informal
# forms that are merged into the species with a `form` context should be
# excluded from `infra_members` and from this step (Coode_2018 rule).
# Unlike flora_copy_down() (categorical only), numeric rows are inherited too:
# each keeps its own `unit` and value_type, and a taxon is silent on a trait
# only if it has no row for it, so no unit check is needed (#244).
flora_inherit_infraspecific <- function(own_rows, members) {
  infra <- members |> filter(rank != "species") |> select(block, species)
  infra |>
    inner_join(
      # mapped rows only: an unmapped clause is not inherited (Ashton_2004)
      own_rows |>
        filter(rank == "species", !is.na(trait)) |>
        rename(species = block),
      by = "species",
      relationship = "many-to-many"
    ) |>
    anti_join(own_rows |> distinct(block, trait), by = c("block", "trait")) |>
    mutate(
      rank_scored_from = "species",
      source_section = "Species description",
      notes = if_else(
        is.na(notes),
        "Inherited from the species description.",
        paste(notes, "Inherited from the species description.")
      )
    ) |>
    select(-species)
}

# Infraspecific taxa described only inside a key get no values, neither their own
# nor copied ones (user, 2026-12-07; SKILL.md "Infraspecific taxa"); their text
# stays as unmapped rows. In TFSS these are the infraspecific taxa of a species
# that has a description of its own; a taxon that carries the description for
# its species has no species rows beside it. Not for FPM, where a variety can
# have its own treatment after the key. Takes the rows just before
# flora_merge_duplicate_keys().
flora_unscore_key_taxa <- function(d) {
  described <- d |>
    filter(
      taxon_rank == "species",
      !is.na(trait),
      is.na(rank_scored_from),
      str_detect(source_section, "^Description")
    ) |>
    pull(taxon_name)
  d <- d |>
    mutate(
      in_key = taxon_rank %in%
        c("subspecies", "variety", "subvariety", "forma") &
        word(taxon_name, 1, 2) %in% described
    )
  notes <- d |>
    filter(in_key, is.na(rank_scored_from), !is.na(trait_value_raw)) |>
    distinct(taxon_name, trait_value_raw, .keep_all = TRUE) |>
    mutate(
      across(
        any_of(c(
          "commonness_qualifier",
          "population_region",
          "form",
          "entity_measured",
          "trait",
          "trait_value",
          "trait_value_clean",
          "value_type",
          "unit",
          "source_id"
        )),
        \(x) NA_character_
      ),
      source_section = "Infraspecific annotation",
      notes = "UNMAPPED: section | text | infraspecific annotation"
    )
  bind_rows(filter(d, !in_key), notes) |>
    select(-in_key)
}

# Merge categorical rows that share every key column, including
# rank_scored_from, but differ in value (two clauses of one description that
# map to one trait; Yao_2010 bark texture, "rarely ovate or falcate" split in
# two). `dataset_test()` fails on these with "cannot pivot wider". Levels are
# merged space-delimited in text order and raw clauses joined with " | ".
# Numeric clashes are left as they are and reported by flora_qa().
#
# Rows that repeat one value from two ranks (Coode_2018: 23 pairs, e.g. genus
# and group both say "raceme") are NOT merged here; use
# flora_drop_redundant_ranks().
flora_merge_duplicate_keys <- function(d) {
  key <- c(
    "taxon_name",
    "trait",
    "rank_scored_from",
    "commonness_qualifier",
    "scoring_certainty",
    "population_region",
    "form",
    "entity_measured",
    "value_type",
    "unit",
    # Rows citing different works are separate observations; merging them
    # kept only the first source_id (Kiew_2010, B. fungosa flower_visitor).
    "source_id"
  )
  key <- intersect(key, names(d))
  mergeable <- d$value_type %in% "mode" & !is.na(d$trait) & d$trait != ""
  # A key with one row keeps its source term as written: splitting it into
  # unique words would drop a repeated word ("cracks in the bare granite
  # rock" -> "cracks the bare granite rock", Jutta_2012).
  merge_words <- \(x) {
    x <- x[!is.na(x)]
    if (length(x) <= 1) {
      return(if (length(x)) x else NA_character_)
    }
    paste(unique(unlist(str_split(x, " "))), collapse = " ")
  }
  keyed <- d[mergeable, ] |>
    group_by(across(all_of(key))) |>
    summarise(
      across(any_of(c("trait_value", "trait_value_clean")), merge_words),
      trait_value_raw = paste(unique(trait_value_raw), collapse = " | "),
      # every row's note survives ("with or without" on a later clause, #243)
      across(any_of("notes"), \(x) {
        x <- unique(x[!is.na(x)])
        if (length(x)) paste(x, collapse = " ") else NA_character_
      }),
      across(everything(), dplyr::first),
      .groups = "drop"
    )
  bind_rows(keyed, d[!mergeable, ]) |>
    select(all_of(names(d)))
}

# Final shape of raw/trait_data.csv. Mapped and unmapped records share the file:
# unmapped rows have a blank `trait`, blank levels and notes starting
# "UNMAPPED:". Verbatim text is kept for every row.
flora_finalise <- function(rows, traits) {
  tn <- names(traits)
  rows |>
    flora_colour_detailed() |>
    flora_vein_hairs() |>
    mutate(
      entity_type = "species",
      in_traits.yml = if_else(!is.na(trait) & trait %in% tn, "x", ""),
      value_type = coalesce(value_type, "mode"),
      source_section = paste0(source_section, ", p.", printed_page),
      trait_value_raw = flora_ascii_raw(trait_value_raw),
      across(
        c(trait_value_raw, trait_value, notes),
        \(x) {
          x |>
            str_replace_all("(?<=[0-9)(])\\s?\u2013\\s?(?=[0-9()])", "--") |>
            # a hyphen, but not that of "3- or 5- (or 7-)foliolate"
            # (Gynostemma, DeWilde_2012 p. 81)
            str_replace_all(
              "(?<=[0-9)(])\\s?-\\s?(?=[0-9]|\\((?!or\\b)|\\)(?! ?[a-z]))",
              "--"
            )
        }
      ),
      notes = flora_vein_count_note(notes, trait_value_raw),
      # a trunk diameter of no stated height (scoring_rules.md, "Trunk
      # diameters"), unless a note says so or the text says "diameter at base"
      notes = if_else(
        trait %in%
          "stem_diameter" &
          !str_detect(
            paste(coalesce(notes, ""), trait_value_raw),
            "(?i)height of measurement|position on the stem|diameter at (the )?(base|widest)"
          ),
        str_trim(paste(
          coalesce(notes, ""),
          "Trunk diameter; no height of measurement stated."
        )),
        notes
      )
    ) |>
    select(any_of(flora_trait_data_cols))
}

# Each flower_colour row gets a flower_colour_detailed row after it, scored
# from the same colour terms with the shared dictionary, so the two traits
# cannot disagree (#270). A hand row whose term is a coarse level
# ("white_cream", Hughes_2013) is scored from its raw text instead.
flora_colour_detailed <- function(
  rows,
  dict = flora_load_dict(
    ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
  )
) {
  fc <- which(rows$trait %in% "flower_colour")
  if (!length(fc)) {
    return(rows)
  }
  coarse <- "^((white_cream|yellow_orange|red_brown|blue_purple)( |$))+$"
  twins <- map(fc, \(i) {
    r <- rows[i, ]
    txt <- if (isTRUE(str_detect(r$trait_value, coarse))) {
      r$trait_value_raw
    } else {
      # a comma keeps the terms apart: "yellow white" is yellowish white
      str_replace_all(r$trait_value, c(" " = ", ", "_" = " "))
    }
    s <- flora_cat_rows("flower_colour_detailed", txt, dict, negation_re = NULL)
    if (is.null(s)) {
      return(NULL)
    }
    mutate(
      r,
      trait = "flower_colour_detailed",
      trait_value = paste(s$trait_value, collapse = " "),
      trait_value_clean = paste(
        unique(unlist(str_split(s$trait_value_clean, " "))),
        collapse = " "
      )
    )
  })
  keep <- !map_lgl(twins, is.null)
  out <- bind_rows(rows, bind_rows(twins[keep]))
  # each twin sorts just after its flower_colour row
  out[order(c(seq_len(nrow(rows)), fc[keep] + 0.5)), ]
}

.flora_vein_re <- paste0(
  "\\b(midribs?|mid-?veins?|midnerves?|veins?|nerves?|venation|",
  "nervation|costae?)\\b"
)

# The part that a hairy clause names: "midrib", "veins" or both, and the blade
# where it is named beside them ("hairs on the veins and blade").
.flora_vein_part <- function(x) {
  x <- paste(x, collapse = " ")
  mid_re <- "\\b(midribs?|mid-?veins?|midnerves?|costae?)\\b"
  part <- c(
    if (str_detect(x, mid_re)) "midrib",
    if (str_detect(str_remove_all(x, mid_re), .flora_vein_re)) "veins"
  )
  if (!length(part)) {
    return(NA_character_)
  }
  if (str_detect(x, "\\b(and blade|blade and|leaf below)\\b")) {
    part <- c(part, "blade")
  }
  str_flatten_comma(part, last = " and ")
}

# Which part of the adult leaf, midrib or veins, does a leaf clause call hairy?
# `organ` is the organ of its unmapped note, for "prominent and hairy beneath"
# under "midrib". NA for alternatives and qualified states ("glabrous or hairy
# on midrib", "sometimes hairy on veins"), and for hairs in the vein axils or
# between the veins. Vectorised.
flora_vein_hairs_on <- function(x, organ) {
  no_re <- paste0(
    "\\bor\\b|glabrous to|to (sub-?)?glabrous|almost|\\baxil|domatia|",
    "without|between|for some time|\\boutside|\\bedges|^hairs (simple|\\d)|",
    # the twigs can bear scales (Aglaia, Mabberley_2007)
    "indumentum (like|similar)|",
    flora_qual_re
  )
  # "and sometimes on the lateral veins" does not qualify the midrib
  tail_re <- " and (sometimes|occasionally|rarely)( also)? .*$"
  # "or" between colours or densities is one state
  same_re <- "\\b(more or less|few or dense|brown or [a-z -]*brown)\\b"
  not_adult_re <- paste0(
    flora_age_re,
    "|expanding|caducous|fugaceous|\\bvar\\.|subsp|",
    flora_hedge_re
  )
  map2_chr(str_to_lower(x), coalesce(organ, ""), \(x, organ) {
    ch <- flora_drop_asides(x) |>
      str_split_1("[,;]") |>
      str_remove_all(same_re) |>
      str_remove(tail_re) |>
      str_squish()
    ch <- ch[str_detect(ch, flora_hair_re) & !str_detect(ch, no_re)]
    named <- ch[str_detect(ch, .flora_vein_re)]
    if (!length(ch) || str_detect(x, not_adult_re)) {
      NA_character_
    } else if (!length(named)) {
      .flora_vein_part(organ)
    } else {
      # "midrib above | and veins below hairy": the list started in the organ
      .flora_vein_part(c(named, if (str_detect(x, "^and ")) organ))
    }
  })
}

# Hairs on the midrib or veins alone make an adult leaf hairy, with a note
# saying so (user, 2026-12-28; #295). The dataset scorers leave such clauses
# unmapped, so they are scored here, once for all: the clause gives the taxon
# its leaf_hairs_adult_leaves row or turns "glabrous" into hairy, and stays
# unmapped beside a row that already says hairy. Values copied from a higher
# rank give way to it, and a silent infraspecific taxon inherits it. Genus and
# family clauses stay unmapped: copy-down is over. A row a scorer took from
# midrib hairs alone gets the same note.
flora_vein_hairs <- function(rows) {
  tr <- "leaf_hairs_adult_leaves"
  vein_note <- \(part) paste0("Hairs stated on the ", part, ".")
  organ <- str_match(rows$notes, "^UNMAPPED: ([^|]*?) \\|")[, 2]
  own <- rows$trait %in% tr & coalesce(rows$rank_scored_from, "own") == "own"

  # "sparsely hairy below and on midrib above" is a hairy blade: no note
  noted <- which(own & rows$trait_value_clean == "hairy" & is.na(rows$notes))
  part <- map_chr(str_to_lower(rows$trait_value_raw[noted]), \(x) {
    ch <- str_split_1(flora_drop_asides(x), "[,;|]")
    ch <- ch[str_detect(ch, flora_hair_re)]
    blade_re <-
      "\\b(below|beneath|surface|blade) and\\b|especially|mainly|all over|rest of"
    only <- all(str_detect(ch, .flora_vein_re) & !str_detect(ch, blade_re))
    if (only) .flora_vein_part(ch) else NA_character_
  })
  noted <- noted[!is.na(part)]
  rows$notes[noted] <- vein_note(part[!is.na(part)])

  hit <- is.na(rows$trait) &
    rows$taxon_rank %notin% c("family", "genus") &
    # a taxon kept unscored on purpose stays so ("Aquilaria sp. 1", Tawan_2004)
    rows$taxon_name %in% rows$taxon_name[!is.na(rows$trait)] &
    str_detect(
      coalesce(organ, ""),
      "leaf|leaves|leaflet|lamina|blade|midrib|vein|venation"
    ) &
    str_detect(str_to_lower(rows$trait_value_raw), flora_hair_re) &
    # the next clause takes the hairs back: "pored, not swollen, pubescent,
    # axillary domatia" (Hopea andersonii), "puberulent, or glabrescent" (H.
    # ferruginea). "Otherwise glabrescent" is the rest of the leaf.
    !str_detect(
      str_to_lower(coalesce(lead(rows$trait_value_raw), "")),
      paste0(
        "^(axillary )?domatia|^(?!otherwise)([a-z]+ ){0,2}",
        "(glabrescent|becoming glabrous( with age)?)$"
      )
    )
  hairs_on <- rep(NA_character_, nrow(rows))
  hairs_on[hit] <- flora_vein_hairs_on(rows$trait_value_raw[hit], organ[hit])
  hit <- !is.na(hairs_on)
  glabrous <- own &
    rows$trait_value_clean == "glabrous" &
    is.na(rows$commonness_qualifier)
  hit <- hit & rows$taxon_name %notin% rows$taxon_name[own & !glabrous]
  taxa <- unique(rows$taxon_name[hit])
  if (!length(taxa)) {
    return(rows)
  }
  from <- hit | glabrous & rows$taxon_name %in% taxa
  rows$.pos <- seq_len(nrow(rows))
  scored <- map_dfr(taxa, \(taxon) {
    here <- from & rows$taxon_name == taxon
    d <- rows[here, ]
    first <- which.max(!is.na(d$trait))
    em <- if (!is.na(d$trait[first])) {
      # the row now speaks for the whole leaf
      na_if(str_remove(d$entity_measured[first], " ?\\w+ surface$"), "")
    } else if (str_detect(d$notes[first], "^UNMAPPED: [^|]*leaflet")) {
      "leaflet"
    } else {
      NA_character_
    }
    d[first, ] |>
      mutate(
        entity_measured = em,
        trait = tr,
        trait_value = "hairy",
        trait_value_clean = "hairy",
        value_type = "mode",
        trait_value_raw = paste(unique(d$trait_value_raw), collapse = " | "),
        notes = vein_note(.flora_vein_part(na.omit(hairs_on[here])))
      )
  })
  silent <- rows |>
    filter(taxon_rank %notin% c("family", "genus", "species")) |>
    # only where the dataset lets it inherit: not a subspecies given only in a
    # key (Prance_1995)
    filter(
      !any(trait %in% tr) & any(rank_scored_from %in% "species"),
      .by = taxon_name
    ) |>
    summarise(
      infra_rank = first(taxon_rank),
      infra_pos = max(.pos, -Inf) + 0.5,
      .by = taxon_name
    ) |>
    rename(infra = taxon_name) |>
    mutate(taxon_name = word(infra, 1, 2)) |>
    inner_join(scored, by = "taxon_name") |>
    mutate(
      taxon_name = infra,
      taxon_rank = infra_rank,
      .pos = infra_pos,
      rank_scored_from = "species",
      source_section = "Species description",
      notes = paste(notes, "Inherited from the species description.")
    ) |>
    select(-infra, -infra_rank, -infra_pos)
  # a clause noted for something else as well ("leaf texture") stays unmapped
  used <- hit & str_detect(rows$notes, "^UNMAPPED: [^|]*\\| indumentum")
  rows |>
    filter(!(used | trait %in% tr & taxon_name %in% taxa)) |>
    bind_rows(scored, silent) |>
    arrange(.pos) |>
    select(-.pos)
}

# A vein clause that gives a number of veins ("lateral veins 6--10 pairs",
# "12--18 per side", "with 8 lateral veins", "basal veins 6--7") is a count,
# not venation, so the counts get their own summary row. Spacing ("1--2 cm
# apart"), fractions of the blade, pattern and relief clauses stay `venation`.
flora_vein_count_note <- function(notes, raw) {
  count_pat <- paste0(
    "[0-9)]\\s*pairs?\\b|\\bper side\\b|\\bon (either|each) side\\b|",
    "\\bin each half\\b|",
    # "8 lateral veins", "15--44 parallel veins"
    "[0-9)]\\s+([a-z]+\\s+)?(veins?|nerves?)\\b|",
    # "basal veins 6--7" with no unit after the number
    "\\b(veins?|nerves?)\\s+\\(?[0-9][0-9()-]*\\s*([,;]|$)"
  )
  is_count <- str_detect(
    coalesce(notes, ""),
    "^UNMAPPED: [^|]*\\b(veins?|nerves?)\\b[^|]* \\| venation\\b"
  ) &
    str_detect(coalesce(raw, ""), count_pat)
  if_else(
    is_count,
    str_replace(notes, " \\| venation\\b", " | count"),
    notes
  )
}

# trait_scoring_method of a row: inferred_from_<rank_scored_from>. A taxon's
# own description (blank or `own`) takes its own taxon_rank: family, genus,
# else species. A subfamily treated as the family rank (Leguminosae
# subfamilies, Hou_2000) counts as family. Unknown ranks give NA. Shared by
# flora_make_data() and flora_qa(), so QA keys match the built data.
flora_scoring_method <- function(rank_scored_from, taxon_rank) {
  own <- is.na(rank_scored_from) | rank_scored_from %in% c("", "own")
  own_rank <- case_when(
    taxon_rank %in% c("family", "genus") ~ taxon_rank,
    taxon_rank == "subfamily" ~ "family",
    TRUE ~ "species"
  )
  rank <- if_else(own, own_rank, rank_scored_from)
  if_else(
    rank %in% c("family", "genus", "species_group", "species"),
    paste0("inferred_from_", rank),
    NA_character_
  )
}

# trait_data.csv -> data.csv for a flora dataset. Adds the three build columns:
#   value                trait_value_clean for numeric traits and the y/n
#                        calendars, else the source term trait_value (mapped to
#                        levels by `substitutions:` in metadata.yml)
#   trait_scoring_method from rank_scored_from; a blank or `own` value takes
#                        the row's taxon_rank (family, genus, else species)
#   source_id           the `source_id` column of trait_data.csv, else `id`
# Unmapped rows (blank trait) stay in trait_data.csv only. Writes only
# data/<id>/data.csv; the build never reads raw/.
flora_make_data <- function(
  id,
  traits = yaml::read_yaml("config/traits.yml")$traits$elements,
  out_file = file.path("data", id, "data.csv")
) {
  td <- read_csv(
    file.path("data", id, "raw", "trait_data.csv"),
    col_types = cols(.default = "c"),
    na = ""
  ) |>
    filter(!is.na(trait), trait != "")
  stopifnot(all(td$trait %in% names(traits)))
  numeric_trait <- map_lgl(td$trait, \(t) {
    identical(traits[[t]]$type, "numeric")
  })
  if ("source_id" %notin% names(td)) {
    td$source_id <- NA_character_
  }
  data <- td |>
    mutate(
      value = if_else(
        numeric_trait | trait %in% c("flowering_time", "fruiting_time"),
        trait_value_clean,
        trait_value
      ),
      trait_scoring_method = flora_scoring_method(rank_scored_from, taxon_rank),
      source_id = coalesce(source_id, id)
    )
  write_csv(data, out_file, na = "")
  invisible(data)
}

# Drop specimen numbers ("Stone 5623", "Corner SFN 29996", "Ng FRI 5646",
# "Beentje et al. 75761") and cited years ("Corner (1978)") from a chunk, so a
# build script's guess at its unmapped character does not read them as a
# count. Case-sensitive: run it before lowering the case.
# shortcut: also drops "<Capitalised word> <3+ digits>" printed as a count
# ("Leaves 120 per crown"); tighten if a family prints counts that way.
flora_strip_specimens <- function(x) {
  str_remove_all(
    x,
    "\\b[A-Z][A-Za-z.]*(?: et al\\.)? (?:\\d{3,}(?![-\\d+])|\\(\\d{4}\\))"
  )
}

# The listed characters of an UNMAPPED note (SKILL.md step 6), each with the
# pattern that finds it in free wording. `description` (several characters, or
# none listed) and `text` (a whole section paragraph) have no pattern.
flora_unmapped_characters <- c(
  size = "\\b(size|length|width|height|diameter|thickness|girth|long|wide|stature)\\b",
  shape = "\\b(shape|outline|cross-section|form)\\b",
  colour = "colou?r",
  count = "\\b(number|count|counts|numerous|per)\\b",
  indumentum = "\\b(indumentum|hairs?|hairy|ciliat\\w*|setae|glabrous|pubescen\\w*)\\b",
  texture = "\\b(texture|fleshy|woody|softness|hardness|flexibility|stickiness)\\b",
  surface = "\\b(surface|relief|glaucous|wax|bullate|sculpture|lenticels|verrucae|dots|blotches)\\b",
  venation = "\\b(venation|veins?|midrib|nerves?)\\b",
  arrangement = "\\b(arrangement|posture|orientation|insertion|overlap|phyllotaxis|position)\\b",
  persistence = "\\b(persisten\\w*|caducous|deciduous|shedding)\\b",
  armature = "\\b(armature|spines?|prickles?|thorns?|unarmed)\\b",
  glands = "\\b(glands?|domatia|nectar\\w*)\\b",
  fusion = "\\b(fusion|fused|connate|adnat\\w*)\\b",
  branching = "\\bbranch\\w*",
  division = "\\b(division|lobes?|lobed|teeth|tooth|segments?)\\b",
  presence = "\\b(absent|absence|presence|present|negative phrase|without)\\b",
  phenology = "\\b(anthesis|flowering|fruiting|phenology|germination)\\b",
  sex = "\\b(sex|sexes|dioec\\w*|monoec\\w*|unisexual|bisexual)\\b",
  description = NA,
  text = NA
)
# Wordings that are the listed character, so nothing moves to <detail>.
flora_unmapped_synonyms <- c(
  number = "count",
  hairs = "indumentum",
  "description clause" = "description"
)

# Organ nouns that only qualify the character in a wording ("midrib relief",
# "lateral vein count", "domatia presence", "overlap with branches", "height at
# first flowering"). Dropped when a wording matches several patterns.
flora_unmapped_qualifiers <- paste0(
  "\\b(veins?|midribs?|nerves?|domatia|glands?|lobes?|branch(es)?)\\b(?= [a-z])|",
  "\\b(at|with) (first )?(anthesis|flowering|fruiting|branches)\\b"
)

# The listed character for a free wording: the one pattern it matches, else
# `description`. Parentheses and quoted terms are comments, so not matched.
flora_unmapped_character <- function(wording) {
  pat <- flora_unmapped_characters[!is.na(flora_unmapped_characters)]
  map_chr(wording, \(w) {
    if (w %in% names(flora_unmapped_characters)) {
      return(w)
    }
    if (w %in% names(flora_unmapped_synonyms)) {
      return(flora_unmapped_synonyms[[w]])
    }
    bare <- str_remove_all(str_to_lower(w), "\\([^)]*\\)|'[^']*'")
    hit <- names(pat)[str_detect(bare, pat)]
    if (length(hit) > 1) {
      bare <- str_remove_all(bare, flora_unmapped_qualifiers)
      hit <- names(pat)[str_detect(bare, pat)]
    }
    if (length(hit) == 1) hit else "description"
  })
}

# Commonness of the rows of one trait in one piece of a sentence: a plain state
# beside a rarer one is the `usually` state ("shrub, rarely climbing").
# `applies` marks the rows the rule is for, such as `value_type == "mode"`.
flora_rare_q <- c(
  "sometimes",
  "rarely",
  "occasionally",
  "very rarely",
  "less often"
)
flora_usually <- function(cq, applies = TRUE) {
  if_else(applies & is.na(cq) & any(cq %in% flora_rare_q), "usually", cq)
}

# The character an unscored clause is about, from its own words, for
# flora_unmapped_note(). The first pattern that fits wins. Vectorised.
flora_character_of <- function(x) {
  lx <- str_to_lower(flora_strip_specimens(x))
  case_when(
    str_detect(lx, "\\d\\)?\\s?(µm|mm|cm|m)\\b") ~ "size",
    str_detect(lx, "\\bglands?\\b|punctate|pellucid") ~ "glands",
    str_detect(lx, paste0("glabr|lepidot|", flora_hair_re)) ~ "indumentum",
    str_detect(lx, "\\bspin(es?|y|ous)\\b|prickl|thorn|armed") ~ "armature",
    str_detect(
      lx,
      paste0(
        "coriaceous|chartaceous|membran|papery|leathery|woody|fleshy|corky|",
        "crustace|horny|bony|\\bhard\\b|rigid|brittle|fibrous|laminated|granular"
      )
    ) ~ "texture",
    str_detect(lx, "vein|venation|reticulat|scalariform") ~ "venation",
    str_detect(lx, "caducous|persistent|fugaceous|deciduous") ~ "persistence",
    str_detect(lx, "connate|united|\\bfree\\b|adnate|joined|fused") ~ "fusion",
    str_detect(lx, "\\d|solitary") ~ "count",
    # word starts only: "paired" and "flowered" are not red, nor is "reduced"
    str_detect(
      lx,
      paste0(
        "\\b(whit|yellow|green|brown|red(?!uc)|black|grey|purpl|orange|pink|cream|",
        "crimson|mauve|violet|tawny|ochre)"
      )
    ) ~ "colour",
    str_detect(lx, "valvate|imbricate|overlapping|inserted") ~ "arrangement",
    .default = "description"
  )
}

# Notes of an unmapped row: "UNMAPPED: <organ> | <character> | <detail>". The
# organ is required (`section` for a whole Distribution, Ecology, ... paragraph
# or sentence). A `character` wording that is not a listed character moves into
# <detail> ahead of `detail`, so the summaries stay comparable across datasets
# and nothing is lost. Vectorised.
flora_unmapped_note <- function(organ, character, detail = NA_character_) {
  n <- max(length(organ), length(character), length(detail))
  if (!length(organ) || !length(character)) {
    return(character(0))
  }
  organ <- str_squish(rep_len(organ, n))
  character <- str_squish(rep_len(character, n))
  detail <- rep_len(detail, n)
  stopifnot(
    !is.na(organ),
    nzchar(organ),
    !is.na(character),
    nzchar(character),
    !str_detect(c(organ, character), fixed("|"))
  )
  ch <- flora_unmapped_character(character)
  moved <- if_else(
    character == ch | character %in% names(flora_unmapped_synonyms),
    NA_character_,
    character
  )
  detail <- map2_chr(moved, detail, \(a, b) {
    s <- str_squish(c(a, b))
    s <- s[!is.na(s) & nzchar(s)]
    if (length(s)) paste(s, collapse = "; ") else NA_character_
  })
  paste0(
    "UNMAPPED: ",
    organ,
    " | ",
    ch,
    if_else(is.na(detail), "", paste0(" | ", detail))
  )
}

# raw/unmapped_terms.csv: a summary of the unmapped rows in trait_data.csv (blank
# `trait`), never the value store. Unmapped rows carry notes built by
# flora_unmapped_note(), the verbatim clause in trait_value_raw, and the page.
flora_unmapped_summary <- function(trait_data) {
  trait_data |>
    filter(is.na(trait) | trait == "") |>
    mutate(
      parts = str_split(str_remove(notes, "^UNMAPPED:\\s*"), "\\s*\\|\\s*"),
      organ = map_chr(parts, 1),
      character = map_chr(parts, \(p) p[2])
    ) |>
    group_by(organ, character) |>
    summarise(
      n_taxa = n_distinct(taxon_name),
      example_taxon = first(taxon_name),
      example_text = str_trunc(first(trait_value_raw), 200),
      printed_page = first(printed_page),
      .groups = "drop"
    ) |>
    arrange(desc(n_taxa), organ, character)
}

# Keep one row where the same taxon, trait, qualifier, context and level was
# scored from several ranks (genus + group, species + group). The most specific
# source wins: own text > species > species_group > genus > family. Coode_2018
# kept both (23 pairs); the build accepts that, but the table is cleaner
# without it. Stops on a source it cannot rank, whose rows would be dropped.
flora_drop_redundant_ranks <- function(d) {
  order_rank <- c("own", "species", "species_group", "genus", "family")
  stopifnot(d$rank_scored_from %in% c(NA, "", order_rank))
  d |>
    mutate(
      .lvl = match(coalesce(na_if(rank_scored_from, ""), "own"), order_rank)
    ) |>
    group_by(
      taxon_name,
      trait,
      commonness_qualifier,
      pick(any_of("scoring_certainty")),
      population_region,
      form,
      entity_measured,
      value_type,
      trait_value_clean
    ) |>
    filter(
      is.na(trait) | trait == "" | value_type != "mode" | .lvl == min(.lvl)
    ) |>
    ungroup() |>
    select(-.lvl)
}
