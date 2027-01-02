# Shared description parser: one parser for every family. The design follows
# AusTraits (`sec_rules` and `units_of()` in data/ABRS_AtoM_2026/raw/
# build_data_csv.R of traitecoevo/austraits.build, by E. Wenk and others):
# split a description into pieces, give each piece an organ, then look up which
# traits that organ can have. The organs are in assets/flora_organs.csv, the
# traits in assets/flora_routes.csv and the words in assets/flora_dictionary.csv.
#
# It does not try to read everything. What it cannot place stays an unmapped
# row, for the family's own script to score (flora_clauses.R). On families it
# had never seen it found 86% of the values scored before; about 6% of its
# values were wrong, so read them against the text (issue #414).
#
# Use: source flora_assemble.R, flora_segment.R and this file, then
#   own <- flora_describe_paras(desc_paras, dict)

flora_asset <- function(file) {
  read_csv(
    file.path(".github/skills/extract-traits-from-floras-my/assets", file),
    col_types = cols(.default = "c")
  )
}

# Words that can stand before the organ noun of a piece.
.flora_lead <- paste0(
  "^(?:(?:and|or|but|with|the|an?|its|each|both|all|usually|often|sometimes|",
  "rarely|mostly|generally|very|young|younger|old|older|mature|ripe|fresh|",
  "adult|functionally|male|female|staminate|pistillate|bisexual|hermaphrodite|",
  # a number after "outer" or "inner", as in AusTraits ("outer 3 tepals")
  "(?:outer|inner)(?:most)?(?: \\d+(?:\\(–\\d+\\))?| two| three)?|",
  "sterile|fertile|upper|lower|lateral|terminal|middle|median|",
  "central|basal|common|main|ultimate|longest|largest|free|solitary|unlobed|lobed|juvenile|stem|cauline|",
  "slender|stout|straight|curved|short|long|individual|single|single-flowered),? )*"
)
.flora_sex_re <- paste0(
  "^(?:(?:and|or|but|with|in|the|functionally) )*",
  "(male|female|staminate|pistillate|bisexual|hermaphrodite)\\b"
)

# "outer petals", "inner 6 tepals": whorls described apart
.flora_whorl <- function(lx) {
  w <- str_match(
    lx,
    paste0(
      "^(?:(?:and|or|but|with|the) )*((?:outer|inner)(?:most)?) ",
      "(?:[\\d(–)]+ |two |three )?",
      "(petals|sepals|tepals?|perianth[ -](?:lobes|segments))"
    )
  )
  if (is.na(w[1])) NA_character_ else paste(w[2], str_replace(w[3], "l$", "ls"))
}

# A piece of nothing but words for a base or an apex goes on with the one before
.flora_base_apex_re <- paste0(
  "^(?:(?:or|and|to|less|more|often|rarely|sometimes|usually|broadly|narrowly|",
  "very|occasionally|shallowly|deeply|strongly|symmetric(?:al)?|unequal|",
  "shortly|long|abruptly|gradually|slightly|almost|nearly|",
  "(?:sub)?(?:rounded|obtuse|acute|cuneate|acuminate|truncate|cordate|",
  "attenuate|blunt|mucronate|caudate|retuse|emarginate|apiculate|cuspidate|",
  "oblique|asymmetric))[ -]?)+$"
)

# One row per comma piece of a description, with its organ and part.
# - A piece that starts with an organ noun sets the organ for the pieces after
#   it, up to the next ";", which goes back to the organ of the sentence.
# - "base", "apex" and other part nouns belong to the leaf blade in a leaf
#   sentence, and to the last organ named elsewhere. They cover their own piece
#   only, except "tube" and "lobe", which last like an organ.
# - The first sentence is the habit.
flora_units <- function(text, organs = flora_asset("flora_organs.csv")) {
  res <- paste0(.flora_lead, "(?:", organs$regex, ")\\b")
  is_part <- organs$type == "part"
  organ_after_with <- regex(
    paste0(
      "^([^(]+?) (?:with|(?<=(?:mm|cm|m) )and) (",
      str_remove(.flora_lead, fixed("^")),
      "(?:",
      paste(organs$regex[!is_part], collapse = "|"),
      ") [^,]*\\d)"
    ),
    ignore_case = TRUE
  )
  sents <- flora_split_sentences(text) |>
    str_remove("\\.$") |>
    # "Leaves: petiole ..." heads the pieces of its sentence
    str_replace_all("^([A-Za-z ]{3,30}): ", "\\1; ") |>
    # "Seeds black with a pink sarcotesta": the colour is that of the sarcotesta
    str_replace_all(
      "(?<=^|; )([Ss]eeds? [^,;]*?[^,; ]) (with [^,;]*sarcotesta)",
      "\\1, \\2"
    )
  u <- map_dfr(seq_along(sents), \(s) {
    pieces <- flora_split_pieces(sents[s], ";")
    map_dfr(seq_along(pieces), \(p) {
      tibble(
        sentence = s,
        piece = p,
        text = flora_split_pieces(pieces[p], ","),
        piece_text = pieces[p]
      )
    })
  }) |>
    # "sterile fronds with stipes to 3 mm", "petiole 2 cm and rachis 4 cm long"
    mutate(text = str_replace(text, organ_after_with, "\\1\n\\2")) |>
    separate_longer_delim(text, "\n")
  lx <- str_to_lower(u$text)
  # length of the noun that each organ row finds at the start of each piece
  len <- vapply(
    res,
    \(r) coalesce(str_length(str_extract(lx, r)), 0L),
    integer(length(lx))
  ) |>
    matrix(nrow = length(lx))
  # the longest noun wins: "calyx lobes" over "calyx"
  best <- function(i, use) {
    n <- len[i, ] * use
    if (any(n > 0)) which.max(n) else NA_integer_
  }
  sex <- coalesce(
    str_match(lx, .flora_sex_re)[, 2],
    # "to 60-flowered in male"
    str_match(lx, "\\bin (?:the )?(male|female)(?: (?:plants?|flowers?))?$")[,
      2
    ]
  )
  tail_part <- case_when(
    str_detect(lx, "\\b(at|towards|near) (the |both )?(very )?base$") ~ "base",
    str_detect(lx, "\\b(at|towards|near) (the )?(very )?(apex|tip)$") ~ "apex",
    str_detect(lx, "\\b(at|along|on) (the )?margins?$") ~ "margin",
    str_detect(
      lx,
      "\\b(above|below|beneath|(upper|lower|both|adaxial|abaxial) (sur)?(face|side)s?)$"
    ) ~ "surface"
  )
  sent_text <- str_to_lower(sents)
  # the lamina of a fern frond is the whole blade, not that of a leaflet
  fern <- str_detect(str_to_lower(text), "\\b(fronds?|sori|sorus)\\b")
  n <- nrow(u)
  organ <- part <- grp <- whorl <- character(n)
  first <- !duplicated(u$sentence)
  new_piece <- !duplicated(u[c("sentence", "piece")])
  for (i in seq_len(n)) {
    r <- best(i, !is_part)
    # "young plants hairy" inside a leaf sentence is not the habit
    if (!first[i] && !is.na(r) && organs$organ[r] == "habit") {
      r <- NA
    }
    if (first[i]) {
      head <- if (is.na(r)) "habit" else organs$organ[r]
      head_group <- if (is.na(r)) "habit" else organs$group[r]
      head_sex <- sex[i]
      last <- head
      # "leaves 3-foliolate; lamina ...": the blades are those of the leaflets
      blade <- if (
        !fern &&
          str_detect(
            sent_text[u$sentence[i]],
            "leaflets|(?<!(1|uni)-?)foliolate"
          )
      ) {
        "leaflet"
      } else {
        "lamina"
      }
    }
    # "tepals 9, oblong; 2.5–3 cm long": the size is that of the tepals
    size_only <- !first[i] &&
      head_group == "flower" &&
      str_detect(lx[i], "^(c\\. )?\\(?\\d[^a-z]*(mm|cm)\\b")
    if (new_piece[i] && !size_only) {
      cur <- head
      cur_part <- NA_character_
      group <- head_group
      cur_whorl <- NA_character_
    }
    organ[i] <- cur
    part[i] <- cur_part
    if (!is.na(r)) {
      organ[i] <- cur <- last <- organs$organ[r]
      group <- organs$group[r]
      cur_whorl <- .flora_whorl(lx[i])
      # a "stalk" is that of the organ of its sentence
      if (cur == "stalk") {
        organ[i] <- cur <- last <- recode_values(
          if (fern) "fern" else head_group,
          "leaf" ~ "petiole",
          "inflorescence" ~ "peduncle",
          "flower" ~ "pedicel",
          "fruit" ~ "fruit stalk",
          default = "stalk"
        )
      }
      # "Leaves 2-pinnate; rachis 15 cm long"
      if (head_group == "leaf" && cur == "inflorescence rachis") {
        organ[i] <- cur <- last <- "leaf rachis"
        group <- "leaf"
      }
      # in a fruit sentence, "stipes" carry the fruit and the calyx is old
      if (head_group == "fruit" && cur == "petiole") {
        organ[i] <- cur <- last <- "fruit stalk"
      } else if (head_group == "flower" && cur == "petiole") {
        # "flowers ..., stipe 5 mm long": the top of the pedicel
        organ[i] <- cur <- last <- "flower stipe"
      } else if (head_group == "fruit" && str_detect(cur, "calyx|sepal")) {
        organ[i] <- cur <- last <- "fruiting calyx"
      } else if (
        head_group == "fruit" && str_detect(lx[i], "^(the )?carpels")
      ) {
        organ[i] <- cur <- last <- "fruit carpel"
        group <- "fruit"
      }
      part[i] <- cur_part <- NA_character_
      if (cur == "leaflet") {
        blade <- cur
      } else if (cur == "lamina") {
        if (fern) {
          blade <- cur
        }
        organ[i] <- cur <- last <- blade
      }
      # "lamina slightly glaucous beneath"
      if (cur %in% c("leaf", blade) && tail_part[i] %in% "surface") {
        organ[i] <- blade
        part[i] <- "surface"
      }
    } else {
      p <- best(i, is_part & organs$group == group)
      if (is.na(p) && !is.na(tail_part[i])) {
        # "acute at apex", "shiny above"
        part[i] <- if (group == "leaf") tail_part[i] else "part"
        organ[i] <- if (group == "leaf") blade else last
      } else if (!is.na(p)) {
        part[i] <- organs$organ[p]
        organ[i] <- if (group == "leaf") blade else last
        if (part[i] == "lobe") {
          # "calyx-tube hairy, teeth 1 mm long": the teeth of the calyx
          organ[i] <- str_remove(organ[i], " tube$")
        }
        if (part[i] %in% c("tube", "lobe", "branch")) {
          cur <- organ[i]
          cur_part <- part[i]
        }
      } else if (
        i > 1 &&
          !new_piece[i] &&
          part[i - 1] %in% c("base", "apex") &&
          str_detect(lx[i], .flora_base_apex_re)
      ) {
        # "base attenuate, rounded or acute"
        part[i] <- part[i - 1]
        organ[i] <- organ[i - 1]
      }
    }
    grp[i] <- group
    whorl[i] <- cur_whorl
    sex[i] <- coalesce(sex[i], head_sex)
  }
  mutate(u, group = grp, organ, part, sex, whorl, .before = text)
}

.flora_count <- paste0(
  "((?:\\(\\d+–\\)\\s?)?\\d+(?:(?:–|-? or |-? to )\\d+)?(?:\\s?\\(–\\d+\\))?)(?![\\d.–/]|\\s?\\(–)"
)
# Text that is not about the living plant of the region: dried specimens, other
# countries, organs nobody has seen.
.flora_skip_re <- paste0(
  "\\b(dried|drying|when dry|in sicco|elsewhere|outside (borneo|malaysia)",
  "|unknown|not (seen|known)|not yet known)\\b"
)
.flora_young_re <- "\\b(young|immature|unripe|juvenile|seedlings?|saplings?|at first)\\b"
# What a size belongs to when it is not the organ's own.
.flora_other_size_re <- paste0(
  "\\b(hairs?|bristles?|teeth|spines?|prickles?|warts?|scales?|glands?|",
  "lenticels?|apart|distant|papillae|ribs?|acumen|mucro|cusp|awns?|beak|deep|",
  "incisions?|reticulations?|galls|widening|inserted|",
  "attached|part|wings?|scars?|synandrium|remnant)\\b|\\b(with|on) [^\\d,]*\\d|(mm|cm) (above|from|below) |",
  "(?<!pedunculate )(?<!peduncled )\\bfor (c\\. )?\\(?\\d|",
  # "connate at base into a tube 4–10 mm", "to 0.5 mm apiculate"
  "\\b(connate|united|fused|joined) [^\\d]*\\d|",
  "(mm|cm) (long )?(apiculate|acuminate|mucronate|cuspidate|aristate|caudate|awned)|",
  # "pileus 4–8 mm long", "increasing to 65 mm"
  "^[^\\d]*\\b\\w+(ing|[^o]us|um) [^\\d]*\\d"
)

# The sizes of one piece, named by what they measure: c(long = "2–3 cm").
# `bare` is a size with no word for its dimension.
.flora_sizes <- function(x) {
  key <- c(
    long = "long\\b",
    wide = "(wide|broad|in width)\\b",
    tall = "(tall|high)\\b",
    thick = "(thick|in thickness)\\b",
    diam = "((in )?diam(eter)?|across|dbh|d\\.b\\.h)\\b"
  )
  size_re <- paste0(.flora_dim_part, "\\s?(mm|cm|m)\\b")
  g <- map_chr(key, \(k) str_extract(flora_grab(x, k), size_re))
  g <- g[!is.na(g)]
  if (!length(g)) {
    b <- str_extract(x, size_re)
    g <- if (is.na(b)) character() else c(bare = b)
  }
  g
}

# Who a value is about: "male flower", "upper surface", "corolla lobe".
.flora_entity <- function(entity, trait, group, sex, lx, whorl) {
  entity <- coalesce(whorl, entity)
  if (entity %in% "surface") {
    side <- str_extract(lx, "upper|adaxial|above|lower|abaxial|beneath|below")
    return(case_when(
      side %in% c("upper", "adaxial", "above") ~ "upper surface",
      is.na(side) ~ NA_character_,
      TRUE ~ "lower surface"
    ))
  }
  sexed <- !is.na(sex) &&
    group %in% c("flower", "inflorescence") &&
    trait %notin% c("flower_structural_sex_type", "sex_type")
  if (!sexed) {
    return(entity)
  }
  sex <- recode_values(
    sex,
    "staminate" ~ "male",
    "pistillate" ~ "female",
    "hermaphrodite" ~ "bisexual",
    default = sex
  )
  str_squish(paste(
    sex,
    if (group == "flower") "flower" else group,
    if (entity %in% c(NA, "flower", "petals")) "" else entity
  ))
}

.flora_score_unit <- function(u, dict, routes) {
  # "leaves (mostly) spiral" is mostly spiral
  text <- str_replace_all(
    u$text,
    "\\((mostly|usually|often|sometimes|rarely)\\)",
    "\\1"
  )
  # "(or elsewhere deciduous)", "(elsewhere to 35 cm)": not about the region
  x <- str_remove_all(text, "\\s?\\([^()]*\\belsewhere\\b[^()]*\\)") |>
    # "to 20(–?50) m long": the book doubts the extreme
    str_remove("\\(–\\s?\\?\\s?[\\d.]+\\)")
  # other asides give no value and no commonness word, "(sometimes longer)"
  plain <- flora_drop_asides(x)
  lx <- str_to_lower(x) |>
    # "1(or 2)-flowered"
    str_replace_all("(?<=\\d)\\s?\\(or (\\d+)\\)", "(–\\1)")
  lplain <- str_to_lower(plain)
  r <- routes[routes$organ == u$organ & routes$part %in% u$part, ]
  # leaves of seedlings, saplings and young plants
  if (
    !nrow(r) ||
      str_detect(lplain, paste0(.flora_skip_re, "|", flora_hedge_re)) ||
      # "(when dry)" is about the clause, "(acumen folded when dry)" is not
      str_detect(lx, paste0("\\((\\w+ )?", .flora_skip_re)) ||
      # "1–1.5 cm (immature) diameter" is not the ripe fruit
      (u$group %in% c("fruit", "seed") && str_detect(lx, .flora_young_re)) ||
      (u$group == "leaf" &&
        # "unlobed (lobed in juvenile forms)" is about the adult leaf
        (str_detect(
          str_remove_all(lx, "\\([^()]* (in|when) [^()]*\\)"),
          .flora_young_re
        ) ||
          # "Leaves when juvenile ovate, up to 14 × 4 cm"
          str_detect(u$piece_text, "^(?i)(\\w+ )?when (juvenile|young)\\b")))
  ) {
    return(NULL)
  }
  # {n} in `when` stands for a count
  r$when <- str_replace_all(r$when, fixed("{n}"), .flora_count)
  ok <- (is.na(r$when) | str_detect(lx, coalesce(r$when, "^"))) &
    (is.na(r$unless) | !str_detect(lx, coalesce(r$unless, "^$")))
  r <- r[ok, ]
  r$entity <- map2_chr(r$entity, r$trait, \(e, t) {
    .flora_entity(e, t, u$group, u$sex, lx, u$whorl)
  })
  out <- list()
  young <- str_detect(lx, .flora_young_re)
  for (i in which(r$measure == "word")) {
    if (young && str_detect(r$trait[i], "hairs|colour|texture")) {
      next
    }
    if (str_detect(r$trait[i], "hairs") && str_detect(lx, flora_age_re)) {
      next
    }
    # "(narrowly) elliptic" is both
    shown <- str_replace_all(
      text,
      "\\((narrowly|broadly)\\) (\\w+)",
      "\\1 \\2 or \\2"
    ) |>
      str_remove_all("\\s?\\([^()]*\\belsewhere\\b[^()]*\\)") |>
      flora_drop_asides()
    # "hairy on the entire surface" is not a margin
    if (r$trait[i] == "leaf_margin") {
      shown <- str_remove_all(shown, "\\bentire (?=surface|length)")
    }
    # "base acute, rounded on one side" is not an orbicular leaf
    if (r$trait[i] == "leaf_shape") {
      shown <- str_remove_all(shown, "\\brounded\\b")
    }
    if (str_detect(r$trait[i], "colour")) {
      # the colour of hairs, and of marks: "cream with pink base"
      if (str_detect(lx, paste0("\\bin bud\\b|", flora_hair_re))) {
        next
      }
      shown <- shown |>
        str_remove(
          "(?i)(^| )(with|(enveloped|covered|surrounded) by) (?!.*sarcotesta).*$"
        ) |>
        str_remove("(?i)^.*\\b(turning|ripening|becoming) ")
    }
    out <- c(out, list(flora_cat_rows(r$trait[i], shown, dict, r$entity[i])))
  }
  # a fixed level, for a word that means it in this organ only
  for (i in which(startsWith(r$measure, "is:"))) {
    level <- str_remove(r$measure[i], "^is:")
    out <- c(
      out,
      list(flora_row(
        r$trait[i],
        level,
        cq = str_match(lplain, flora_qual_re)[, 2],
        em = r$entity[i],
        notes = r$note[i],
        raw = x
      ))
    )
  }
  # "stamens including the appendage 7–9 mm long", "flowers including the
  # 10–20 mm-long stipe 18–35 × 1.5–3 mm"
  size_note <- str_extract(
    lplain,
    paste0(
      "\\b(including|excluding|without) the ([\\d.(–)]+( ?mm| ?cm)?([ -]long)? )?",
      "[a-z]+(?= (c\\. )?\\(?\\d)"
    )
  )
  if (!is.na(size_note)) {
    plain <- str_remove(plain, fixed(size_note))
    lplain <- str_remove(lplain, fixed(size_note))
    size_note <- paste0("Size ", size_note, ".")
  }
  size_trait <- \(m) r[r$measure == m, ]
  if (
    !is.null(flora_grab_dims(plain)) &&
      !str_detect(lplain, "\\b(wings?|scars?)\\b")
  ) {
    k <- bind_rows(size_trait("long")[1, ], size_trait("wide")[1, ])
    if (!all(is.na(k$trait))) {
      dims <- flora_dim_rows(
        c(k$trait, size_trait("thick")$trait[1]),
        plain,
        flora_grab_dims,
        coalesce(k$entity[1], k$entity[2])
      )
      if (!is.na(size_note)) {
        dims$notes <- paste(size_note, dims$notes)
      }
      out <- c(out, list(dims))
    }
  } else if (!str_detect(lplain, .flora_other_size_re)) {
    sizes <- .flora_sizes(plain)
    # the diameter of a climbing stem is not that of a trunk
    if (
      u$group == "habit" && str_detect(u$piece_text, "(?i)climb|liana|creep")
    ) {
      sizes <- sizes[names(sizes) != "diam"]
    }
    # "tree to 20(–25) m tall, 50 cm diameter", "tree 10–20 m tall, 50 cm
    # diameter": the diameter is that of the largest trees
    if (
      u$group == "habit" &&
        "diam" %in% names(sizes) &&
        str_detect(
          u$piece_text,
          "(\\bto (c\\. )?|–)[\\d.]+\\)? ?(\\(–[\\d.]+\\) ?)?m\\b"
        )
    ) {
      sizes[["diam"]] <- paste("to", str_remove(sizes[["diam"]], "^(up )?to "))
    }
    for (m in names(sizes)) {
      k <- size_trait(m)
      for (j in seq_len(nrow(k))) {
        out <- c(
          out,
          list(flora_value_rows(
            k$trait[j],
            sizes[[m]],
            k$entity[j],
            coalesce(size_note, k$note[j]),
            cq_text = plain
          ))
        )
      }
    }
  }
  for (i in which(r$measure %in% c("count", "pairs"))) {
    # the number of outer tepals is not that of all tepals
    if (r$trait[i] == "flower_perianth_parts_count" && !is.na(u$whorl)) {
      next
    }
    # "(15°–)20°–30°"
    m <- str_match(str_remove_all(lx, "[°º](?=\\s?[–)(])"), r$when[i])[1, -1]
    if (!all(is.na(m))) {
      n <- m[!is.na(m)][1]
      # "5 or 4" is 4–5
      if (str_detect(n, "^\\d+-? (or|to) \\d+$")) {
        n <- paste(
          sort(parse_number(str_split_1(n, "-? (or|to) "))),
          collapse = "–"
        )
      }
      # "(3–)4 or more": at least 4, rarely 3
      least <- if (str_detect(lx, "\\d or more\\b")) {
        str_match(n, "^\\((\\d+)–\\)\\s?(\\d+)$")[1, ]
      }
      n_rows <- flora_count_rows(
        r$trait[i],
        x,
        if (length(least) && !is.na(least[1])) least[3] else n,
        r$entity[i],
        r$note[i],
        unit = if (r$measure[i] == "pairs") {
          "pairs"
        } else {
          .flora_units[[r$trait[i]]] %||% "{count}"
        }
      )
      if (length(least) && !is.na(least[1])) {
        n_rows <- bind_rows(
          mutate(n_rows, cq = "usually"),
          mutate(
            n_rows,
            cq = "extreme_range",
            trait_value = least[2],
            trait_value_clean = least[2]
          )
        )
      }
      out <- c(out, list(n_rows))
    }
  }
  out <- bind_rows(out)
  if (!nrow(out)) {
    return(NULL)
  }
  creeper <- out$trait %in% "plant_growth_form" & str_detect(lplain, "creeper")
  out$notes[creeper] <- "Source says 'creeper', scored as climber."
  mutate(out, trait_value_raw = u$text)
}

# All rows of one description: scored pieces, and every other piece as an
# unmapped row with its organ.
flora_describe <- function(
  text,
  dict,
  routes = flora_asset("flora_routes.csv"),
  organs = flora_asset("flora_organs.csv")
) {
  text <- flora_norm(text) |>
    # "8–15 x1–3 mm", "(6–)10–20 x (2–)4 cm"
    str_replace_all(c(
      "\uf020" = " ", # a space of the symbol font in the 1996 PDFs
      "(?<=\\()-(?=\\d)|(?<=\\d)-(?=\\))" = "–", # "15(-30) m"
      "(?<=[\\d)])\\s*[x×]\\s*(?=[(\\d])" = " × "
    ))
  u <- flora_units(text, organs) |> mutate(id = row_number())
  rows <- map_dfr(seq_len(nrow(u)), \(i) {
    r <- .flora_score_unit(as.list(u[i, ]), dict, routes)
    if (is.null(r)) NULL else mutate(r, id = i)
  })
  # hairs of the blade are stated per surface, over several pieces
  hairs <- u |>
    filter(
      organ %in% c("leaf", "lamina", "leaflet"),
      part %in% c(NA, "surface"),
      !str_detect(str_to_lower(text), .flora_skip_re)
    ) |>
    mutate(
      blade = organ,
      organ = "lamina",
      # the helper reads "lamina glabrous", "upper surface"
      text = text |>
        str_replace(
          "(?i)^(leaves|leaflets|(leaf )?blades?|laminae) ",
          "lamina "
        ) |>
        str_replace_all(c(
          "(?i)adaxial" = "upper",
          "(?i)abaxial|under(?=surface)" = "lower"
        ))
    ) |>
    group_split(sentence) |>
    map_dfr(\(s) {
      h <- flora_leaf_hairs(s)
      if (is.null(h)) {
        return(NULL)
      }
      leaflet <- any(s$blade == "leaflet")
      mutate(
        h$row,
        entity_measured = if (leaflet) "leaflet" else NA_character_,
        trait_value_raw = paste(u$text[h$ids], collapse = ", "),
        id = h$ids[1]
      )
    })
  # "twigs puberulous, soon glabrescent" is a change with age
  bare <- u |>
    filter(
      organ == "twig",
      str_detect(map_chr(text, flora_drop_asides), "(?i)glabrescent|glabrate")
    )
  scored <- bind_rows(tibble(id = integer()), rows, hairs) |>
    left_join(select(u, id, organ, part, piece_text), by = "id") |>
    filter(!(trait %in% "stem_hairs" & piece_text %in% bare$piece_text))
  # "sepals 5, petals 5 or 6": the petals give the number of parts
  merism <- scored$trait %in% "flower_perianth_merism"
  sex <- coalesce(u$sex[scored$id], "")
  petals <- merism & scored$organ %in% c("petal", "corolla")
  sepals <- merism & scored$organ %in% c("sepal", "calyx", "calyx lobe")
  scored <- scored[!(sepals & sex %in% sex[petals]), ]
  unmapped <- u |>
    filter(
      id %notin% scored$id,
      !flora_label_only(.data$text, .data$piece_text)
    ) |>
    transmute(
      id,
      organ,
      part,
      piece_text,
      trait_value_raw = text,
      notes = flora_unmapped_note(
        if_else(is.na(part), organ, paste(organ, part)),
        flora_character_of(text)
      )
    )
  bind_rows(scored, unmapped) |> arrange(id)
}

# The description paragraphs of a family (flora_segment()), as rows with their
# pages. `hand` holds the clauses that the parser reads wrongly or not at all,
# typed with taxon() (flora_clauses.R): its rows replace those of the same
# clause. Other arguments go to flora_describe(), such as `routes` and `organs`
# with a family's own rows added to the shared ones.
flora_describe_paras <- function(paras, dict, hand = NULL, ...) {
  own <- map_dfr(seq_len(nrow(paras)), \(i) {
    p <- paras[i, ]
    d <- flora_describe(p$text, dict, ...)
    cl <- distinct(d, id, .keep_all = TRUE) |>
      transmute(id, text = trait_value_raw) |>
      flora_chunk_pages(flora_norm(p$text), p)
    left_join(d, select(cl, -text), by = "id") |>
      mutate(block = p$block, rank = p$rank, source_section = "Description")
  })
  if (is.null(hand)) {
    return(own)
  }
  key <- c("block", "trait_value_raw")
  lost <- anti_join(hand, own, by = key)
  if (nrow(lost)) {
    stop(
      "Not a clause of its description: ",
      paste(unique(paste(lost$block, lost$trait_value_raw)), collapse = "; ")
    )
  }
  pages <- distinct(own, block, trait_value_raw, .keep_all = TRUE) |>
    select(all_of(key), pdf_page, printed_page)
  bind_rows(
    anti_join(own, hand, by = key),
    hand |>
      select(-any_of(c("pdf_page", "printed_page"))) |>
      left_join(pages, by = key)
  )
}

# The rows of a family from the scored clauses: text of the later sections as
# unmapped rows, the hand-made `manual` rows, and what species and varieties
# take from higher ranks. `flags` has one row per taxon that needs a remark:
#   taxon_name, taxon_rank, status, flag   for taxon_flags.csv
#   note   added to every value of a taxon that is not native ("Cultivated, not
#          native."); such a taxon gets no region.
# `not_copied` (block, trait): what a taxon does not take from a higher rank.
.flora_all_rows <- function(
  own,
  paras,
  traits,
  manual = NULL,
  flags = NULL,
  not_copied = NULL
) {
  later <- paras |>
    filter(section %notin% c("Description", "Nomenclature")) |>
    mutate(trait_value_raw = map(text, flora_split_sentences)) |>
    select(block, rank, section, pdf_page, printed_page, trait_value_raw) |>
    unnest(trait_value_raw) |>
    mutate(
      trait_value_raw = str_squish(trait_value_raw),
      trait = NA_character_,
      notes = flora_unmapped_note("section", "text", str_to_lower(section))
    ) |>
    filter(trait_value_raw != "") |>
    rename(source_section = section)
  members <- .flora_taxa(paras) |>
    transmute(
      block,
      genus = word(block, 1),
      group = NA_character_,
      species,
      rank
    )
  higher <- own
  if (!is.null(manual)) {
    higher <- manual |>
      filter(taxon_rank %in% c("family", "genus")) |>
      select(
        block = taxon_name,
        rank = taxon_rank,
        cq = commonness_qualifier,
        everything(),
        -rank_scored_from
      ) |>
      bind_rows(own)
  }
  not_copied <- not_copied %||% tibble(block = character(), trait = character())
  inherited <- flora_inherit_infraspecific(own, members) |>
    select(-any_of("rank")) |>
    anti_join(not_copied, by = c("block", "trait"))
  # what a variety takes from its species comes before the genus and family
  copied <- flora_copy_down(higher, own, members) |>
    anti_join(inherited, by = c("block", "trait")) |>
    anti_join(not_copied, by = c("block", "trait"))
  not_native <- if (!is.null(flags)) {
    filter(flags, !is.na(note)) |> select(taxon_name, native_note = note)
  } else {
    tibble(taxon_name = character(), native_note = character())
  }
  # no clause of the family may be hedged
  bind_rows(
    tibble(scoring_certainty = character()),
    own,
    copied,
    inherited,
    later
  ) |>
    select(-rank) |>
    left_join(distinct(paras, block, taxon_rank = rank), by = "block") |>
    left_join(not_native, by = c("block" = "taxon_name")) |>
    transmute(
      taxon_name = block,
      taxon_rank,
      rank_scored_from,
      commonness_qualifier = cq,
      scoring_certainty,
      # an FPM description is that of the taxon in Peninsular Malaysia; family
      # and genus statements carry no region
      population_region = if_else(
        taxon_rank %notin%
          c("family", "genus") &
          is.na(native_note) &
          !is.na(trait) &
          coalesce(rank_scored_from, "species") == "species",
        "Peninsular Malaysia",
        NA_character_
      ),
      form = NA_character_,
      entity_measured,
      trait,
      trait_value_raw,
      trait_value,
      trait_value_clean,
      value_type,
      unit,
      source_section,
      pdf_page,
      printed_page,
      notes = if_else(
        is.na(native_note) | is.na(trait),
        notes,
        str_trim(paste(coalesce(notes, ""), native_note))
      ),
      source_id = NA_character_
    ) |>
    bind_rows(manual) |>
    flora_merge_duplicate_keys() |>
    flora_drop_redundant_ranks() |>
    arrange(
      match(
        taxon_rank,
        c("family", "genus", "species", "subspecies", "variety")
      ),
      taxon_name,
      pdf_page
    ) |>
    flora_finalise(traits)
}

# Species and varieties that get rows. A species with no description, of which
# only a variety is described, is not in the region itself.
.flora_taxa <- function(paras) {
  described <- unique(paras$block[paras$section == "Description"])
  paras |>
    filter(rank %notin% c("family", "genus")) |>
    distinct(block, rank) |>
    mutate(species = word(block, 1, 2)) |>
    filter(
      rank != "species" |
        block %in% described |
        block %notin% species[block %in% described & rank != "species"]
    )
}

# Last call of a build script: writes raw/trait_data.csv, unmapped_terms.csv and
# taxon_flags.csv, then data.csv. Reads raw/manual_rows.csv if there is one.
# The arguments are those of .flora_all_rows().
flora_write_dataset <- function(
  id,
  own,
  paras,
  traits,
  flags = NULL,
  not_copied = NULL
) {
  raw_dir <- file.path("data", id, "raw")
  manual_file <- file.path(raw_dir, "manual_rows.csv")
  manual <- if (file.exists(manual_file)) {
    read_csv(
      manual_file,
      col_types = cols(.default = "c", pdf_page = "i", printed_page = "i")
    )
  }
  out <- .flora_all_rows(own, paras, traits, manual, flags, not_copied)
  # a context column without values fails dataset_test()
  if (all(is.na(out$scoring_certainty))) {
    out$scoring_certainty <- NULL
  }
  taxa <- .flora_taxa(paras) |> transmute(taxon_name = block, taxon_rank = rank)
  if (!is.null(flags)) {
    taxa <- full_join(taxa, flags, by = c("taxon_name", "taxon_rank"))
  }
  flags_out <- taxa |>
    left_join(
      out |>
        filter(!is.na(trait), trait != "") |>
        count(taxon_name, name = "n_mapped_rows"),
      by = "taxon_name"
    ) |>
    transmute(
      taxon_name,
      taxon_rank,
      status = coalesce(status, "accepted"),
      n_mapped_rows,
      flag = coalesce(flag, "")
    )
  write_csv(out, file.path(raw_dir, "trait_data.csv"), na = "")
  write_csv(
    flora_unmapped_summary(out),
    file.path(raw_dir, "unmapped_terms.csv"),
    na = ""
  )
  write_csv(flags_out, file.path(raw_dir, "taxon_flags.csv"), na = "")
  flora_make_data(id)
}
