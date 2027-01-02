# Text and number helpers shared by every Flora of Peninsular Malaysia (FPM) /
# Tree Flora of Sabah and Sarawak (TFSS) family parser. Taken from the code that
# was copied unchanged between data/Coode_2018 and data/Lim_2010, plus the
# generic fixes the notes asked for, and the organ tables, size and leaf-hair
# scorers of the DeWilde clause parsers. Clause rules and colour scoping stay in
# the family's raw/build_trait_data.R; a family puts its own organ rows first.
#
# Use: source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")
# Run from the repository root.

suppressPackageStartupMessages(library(tidyverse))
# The project .Rprofile attaches traits.build (and so dplyr) before stats, so
# stats::filter and stats::lag would otherwise mask the dplyr verbs.
filter <- dplyr::filter
lag <- dplyr::lag

# ---- source fixes and normalisation -------------------------------------------

# Per-family source repairs live in raw/source_fixes.csv
# (pattern, replacement, page, reason). Apply once to description paragraphs,
# using the printed page to scope each fix. Unmatched patterns are reported.
flora_apply_fixes <- function(x, fixes, page = NULL) {
  if (is.null(fixes) || !nrow(fixes)) {
    return(x)
  }
  if (!is.null(page) && length(page) != length(x)) {
    stop("`page` must have the same length as `x`.")
  }
  if (anyNA(fixes$pattern) || anyNA(fixes$replacement)) {
    stop("Source fixes require non-missing patterns and replacements.")
  }
  for (i in seq_len(nrow(fixes))) {
    applicable <- if (
      is.null(page) || is.na(fixes$page[i]) || fixes$page[i] == ""
    ) {
      rep(TRUE, length(x))
    } else {
      !is.na(page) & page == fixes$page[i]
    }
    hit <- applicable & !is.na(x) & str_detect(x, fixes$pattern[i])
    if (!any(hit, na.rm = TRUE)) {
      warning(
        "Source fix matched nothing: ",
        fixes$pattern[i],
        " (p. ",
        fixes$page[i],
        ")"
      )
    }
    x[!is.na(hit) & hit] <- str_replace_all(
      x[!is.na(hit) & hit],
      fixes$pattern[i],
      fixes$replacement[i]
    )
  }
  x
}

# Generic clean-up only: soft hyphens, "elliptic- obovate", spacing around en
# dashes between digits, "14 by 7" -> "14 x 7". Keep true en dashes and x signs.
flora_norm <- function(x) {
  x |>
    str_replace_all(
      "\\b(narrowly|broadly) to (narrowly|broadly) ([a-z]+)",
      "\\1 \\3 to \\2 \\3"
    ) |>
    str_replace_all("\u00ad", "") |>
    # "9 mm diam. Seeds ovoid": this stop also ends the sentence
    str_replace_all("\\bdiam\\.(?= [A-Z])", "diameter.") |>
    str_replace_all("\\bdiam\\.", "diameter") |>
    # a full stop with no space after it ("pinkish.Twigs", DeWilde_2018
    # p. 161); a capital before the stop ("E.glaber") is left alone
    str_replace_all("(?<=[a-z])\\.(?=[A-Z][a-z])", ". ") |>
    # "apex acuminate rarely caudate": a commonness word between two
    # adjectives with no "or" qualifies the second (Hou_2000 p. 165)
    str_replace_all(
      paste0(
        "(?<=[a-z](ate|ous|ic|ed)) (sometimes|rarely|occasionally) ",
        "(?=[a-z]+(ate|ous|ic)\\b)"
      ),
      " or \\2 "
    ) |>
    # "up to 45 m (rarely more) tall": the aside after the keyword, so a
    # size grabber reads "45 m tall" (Hou_2000, Intsia palembanica p. 152)
    str_replace_all(
      "(\\d\\s?(?:mm|cm|m)) (\\((?:rarely|or) more\\)) (tall|high|diameter)",
      "\\1 \\3 \\2"
    ) |>
    # a minus sign is a dash, but not between words: "5(\u22126)", "2\u2212many"
    # (Madani_1995 pp. 321, 339)
    str_replace_all("(?<![a-z])\u2212|\u2212(?![a-z])", "\u2013") |>
    str_replace_all("\u2013 ", "\u2013") |>
    # a hyphen or figure dash (U+2012) between digits is a range ("4-5
    # flowers", "Lamina 9\u201228 cm long", FPM fern volumes)
    # also before a bracketed extreme ("26\u201339(\u201253) pairs", Asplenium
    # normale, Beentje_2020)
    str_replace_all("(?<=[\\d(])\\s?\u2012\\s?(?=\\d)", "\u2013") |>
    str_replace_all("(?<=\\d)-(?=\\d)", "\u2013") |>
    # "7\u201317 x 2\u20138 cm" (Bruguiera cylindrica, Madani_1995 p. 324)
    str_replace_all(
      "(?<=[\\d)])\\s?x\\s?(?=\\(?\\d|(c\\.|to) ?\\d)",
      " \u00d7 "
    ) |>
    str_replace_all("(?<=\\d)\\s?\u2013\\s?(?=\\d)", "\u2013") |>
    # a font that prints the dash as "\u00d7": "4\u00d75-lobed" is a count, not
    # a size (Gmelina, Bramley_2011 p. 37)
    str_replace_all(
      "(?<=\\d)\\s?\u00d7\\s?(?=\\d+(-[a-z]| (ovules|seeds|pairs)\\b))",
      "\u2013"
    ) |>
    str_replace_all(
      "\\) by \\(|(?<=\\d) by (?=[\\d(])",
      # several in one clause: "30 by 8 mm ... 35 by 8 mm" (Yao_2015 p. 16)
      \(m) if_else(str_detect(m, "^\\)"), ") \u00d7 (", " \u00d7 ")
    ) |>
    str_squish()
}

# trait_value_raw convention: x for the multiplication sign, +/- for the
# plus-minus sign.
flora_ascii_raw <- function(x) {
  x |>
    str_replace_all("\u00d7", "x") |>
    str_replace_all("\u00b1", "+/-")
}

# ---- sentences, pieces, parentheses -----------------------------------------------

# Sentence split protecting abbreviations ("c. 2", "E. glaber", "e.g.",
# infrageneric ranks "subgen. Pseudojaca", "sect. Ficus").
flora_split_sentences <- function(x) {
  str_split(
    x,
    paste0(
      "(?<!\\bc|\\b[A-Z]|e\\.g|\\bsp|subsp|var|Fig|\\bca",
      "|subgen|\\bsect|subsect|\\bser",
      # place names: "Mt. Tawai", "Bt. Raya", "Sg. Pahang", "4th Div."
      "|\\bMt|\\bBt|\\bSg|\\bDiv|\\bRd|\\bProv",
      # ranks and cited works: "Subfam. Zanonioideae" (DeWilde_2012 p. 57),
      # "Malay. Nat. J." (Staples_2015 p. 136), "Gard. Bull." (Bramley_2022)
      "|\\b[Ss]ubfam|\\bTrop|\\bBot|\\bCurr|\\bSci|\\bMalay|\\bNat|\\bEcol",
      "|\\bGard|\\bBull|\\bFl|\\bpers|\\bHort|\\bSyst|\\bEvol|\\bPhytochem",
      ")\\.\\s+(?=[A-Z])"
    )
  )[[1]]
}

# Split on commas and semicolons that are outside parentheses. Splitting inside
# them lost "5--6 x c. 2 mm" in "(possibly more, petals strongly incurved)".
flora_split_pieces <- function(x, sep = c(",", ";")) {
  chars <- strsplit(x, "")[[1]]
  depth <- 0L
  start <- 1L
  out <- character()
  for (i in seq_along(chars)) {
    if (chars[i] == "(") {
      depth <- depth + 1L
    } else if (chars[i] == ")") {
      depth <- max(0L, depth - 1L)
    } else if (depth == 0L && chars[i] %in% sep) {
      out <- c(out, substr(x, start, i - 1L))
      start <- i + 1L
    }
  }
  out <- c(out, substr(x, start, nchar(x)))
  str_squish(out)[nzchar(str_squish(out))]
}

# TRUE for a chunk that is only an organ-group label: "Flowers" from
# "Flowers: buds ...; calyx ..." (#263). Filter the unmapped rows with it, after
# the organ is carried to the following chunks. The label must be a whole ";"
# piece: in a comma list ("Inflorescence, petiole and leaf bud pubescent") the
# noun says which organs the character applies to, so it stays an unmapped row.
flora_label_only <- function(text, piece_text) {
  text == piece_text &
    str_detect(text, "^[A-Z]") &
    str_detect(
      str_to_lower(text),
      paste0(
        "^((male|female|bisexual) )?(leaves|leaflets|flowers?|fruits?|seeds?",
        "|inflorescences?|infructescences?)$"
      )
    )
}

# Remove parenthetical asides that are not measurement extremes, e.g.
# "(including acumen)", "(possibly more, petals strongly incurved)". Asides are
# kept in attr(, "asides") so a hedge can still go in `notes`.
flora_drop_asides <- function(x) {
  # "pale yellow (rarely white)" (Operculina riedeliana, Staples_2015 p. 187):
  # a rarer state, not an aside. Not beside a size, where the commonness word
  # would pass to the number, and not "(rarely more)" or "(sometimes hard in
  # dried specimens)" (Phaleria, Tawan_2004 p. 475).
  if (!str_detect(x, "\\d")) {
    x <- str_replace_all(
      x,
      paste0(
        "\\s*\\((?:or )?((?:very )?(?:rarely|sometimes|occasionally|seldom)) ",
        "(?!(?:more|less|longer|shorter|larger|smaller|wider|fewer)\\b)",
        "(?![^()]*\\bdried\\b)",
        "([^()]*)\\)"
      ),
      ", \\1 \\2"
    )
  }
  re <- "\\((?![\u2013\\d]|c\\.)[^)]*\\)"
  asides <- str_extract_all(x, re)[[1]]
  out <- str_squish(str_remove_all(x, re))
  attr(out, "asides") <- asides
  out
}

flora_qual_words <- c(
  "usually",
  "often",
  "sometimes",
  "rarely",
  "occasionally",
  "mostly",
  "generally",
  "frequently",
  "less often",
  "more often",
  "more frequently",
  "less frequently",
  "less commonly",
  "more commonly",
  "commonly",
  "exceptionally",
  "very rarely",
  "very occasionally",
  "typically",
  # "or seldom herbs" (Jones_1995 family), "seldom with buttresses"
  # (DeWilde_2018)
  "seldom"
)
flora_qual_re <- paste0("\\b(", paste(flora_qual_words, collapse = "|"), ")\\b")
# any case: "Probably epiphytic shrub" (Fagraea tuyukii, Wong_1996 p. 197)
flora_hedge_re <- "\\b((?i:probably|perhaps|apparently|possibly|presumably|seemingly))\\b"
# A negation word before a term in its chunk ("without buttresses", "not
# auricled") stops flora_cat_rows() scoring that term (standing rule
# "Negative phrases"). "but" ends the negation: "not cuneate but rounded".
flora_negation_re <- "\\b(without|not|no|non|never|lacking|neither|nor)\\b"
# "with or without X" says X varies, so it is not a negation: X keeps its level
# and flora_cat_rows() notes the phrase (#243: Toona ciliata buttresses,
# Mabberley_2007 p. 200).
flora_varies_re <- "\\b(with or without|without or with)\\b"
# "X or not" says the same (#378: fruits "faintly ridged or not", Symplocos
# anomala, Pearce_2004 p. 399).
flora_or_not_re <- "^[a-z-]* or not\\b"
# "hardly X" denies only the word after it: "hardly buttressed tree" is a tree
# (#378: margin "hardly revolute", Dipterocarpus pachyphyllus, Ashton_2004).
flora_hardly_re <- "\\b(hardly|scarcely|barely)\\s+$"
# Levels that mean absence stay scorable after a negation word.
flora_absence_level_re <- "absent|glabrous"
# A "sub" prefix meaning "nearly" (#270, sister rule, user 2026-12-08): a term
# no dictionary row matches is scored again without it, so subopposite ->
# opposite. Own sub- and semi- levels (subglaucous, subshrub) have their own
# rows, which match first. The lookahead skips words where "sub" is not
# "nearly" (subulate, suberose, subsp., substrate, subtending, subcanopy).
flora_sub_re <- paste0(
  "(?i)(?<![a-z])sub-?(?=[a-z])(?!(ulate|er(ose|ous|in)|sp\\b|spec|strat|",
  "tend|ject|sequ|gen|fam|trop|montane|alpine|sect|canopy|terranean|merged|",
  "epiderm|divid|unit|class|group|ordin|stant|mit))"
)
# x with each "sub" prefix of flora_sub_re masked by "~" of the same length, so
# match positions still index the original text.
.flora_sub_mask <- function(x) {
  str_replace_all(x, flora_sub_re, \(m) strrep("~", nchar(m)))
}

# ---- numbers ------------------------------------------------------------------------

.flora_num <- "\\d+(?:\\.\\d+)?"
# (a-)b-c(-d) with optional "c." / "to" / "to c." and an optional unit
.flora_range_re <- paste0(
  "(?:\\((",
  .flora_num,
  ")\u2013\\)\\s?)?", # 1 extreme min
  "(to\\sc\\.\\s?|c\\.\\s?|to\\s)?", # 2 c. / to / to c.
  "(",
  .flora_num,
  ")", # 3 low
  "(?:\u2013(",
  .flora_num,
  "))?", # 4 high
  "(?:\\s?\\(\u2013(",
  .flora_num,
  ")\\))?", # 5 extreme max
  # a closing bracket may end the text: "12\u201325(\u201332)" (Beentje_2020 p. 206)
  "\\s?(kg/m3|mm|cm|m)?(?:\\b|(?<=\\)))" # 6 unit
)

flora_parse_range <- function(s) {
  m <- str_match(s, .flora_range_re)
  if (is.na(m[1, 1])) {
    return(NULL)
  }
  r <- tibble(
    xmin = as.numeric(m[, 2]),
    approx = m[, 3],
    lo = as.numeric(m[, 4]),
    hi = as.numeric(m[, 5]),
    xmax = as.numeric(m[, 6]),
    unit = m[, 7]
  )
  # A range printed backwards ("1.5–1.2 cm", Lophopetalum beccarianum,
  # Kochummen_1995_2 p. 132) is a misprint: which number is wrong is unknown,
  # so nothing is scored. An average printed outside its range ("c. 16(2–7) cm",
  # Syzygium peregrinum, Ashton_2011 question 6) stays.
  ends <- c(
    r$xmin,
    if (r$approx %notin% c("c.", "c. ")) c(r$lo, r$hi),
    r$xmax
  )
  if (is.unsorted(ends, na.rm = TRUE)) NULL else r
}

# Rows for one numeric value. Typical range -> minimum + maximum; single or
# "c." value -> mean; "c. a-b" -> minimum + maximum; "to X" and "to c. X"
# (Ailanthus integrifolia, Kulip_1995 p. 424) -> maximum;
# "to a-b" -> minimum + maximum.
# Parenthetical extremes go on commonness_qualifier = extreme_range rows, and
# the typical rows become `usually` (the convention used by all three FPM
# datasets).
flora_num_rows <- function(r, unit = r$unit) {
  if (is.null(r)) {
    return(NULL)
  }
  out <- list()
  ap <- coalesce(str_trim(r$approx), "")
  if (ap == "c." && is.na(r$hi)) {
    out[[1]] <- tibble(value = r$lo, value_type = "mean", cq = NA_character_)
  } else if (str_starts(ap, "to") && is.na(r$hi)) {
    # "to a-b" is a range, not a maximum of a (Hughes_2013 "to 10-15 m tall").
    out[[1]] <- tibble(value = r$lo, value_type = "maximum", cq = NA_character_)
  } else if (is.na(r$hi)) {
    out[[1]] <- tibble(value = r$lo, value_type = "mean", cq = NA_character_)
  } else {
    out[[1]] <- tibble(
      value = c(r$lo, r$hi),
      value_type = c("minimum", "maximum"),
      cq = NA_character_
    )
  }
  if (!is.na(r$xmin) || !is.na(r$xmax)) {
    out[[1]]$cq <- "usually"
    if (!is.na(r$xmin)) {
      out[[2]] <- tibble(
        value = r$xmin,
        value_type = "minimum",
        cq = "extreme_range"
      )
    }
    if (!is.na(r$xmax)) {
      out[[3]] <- tibble(
        value = r$xmax,
        value_type = "maximum",
        cq = "extreme_range"
      )
    }
  }
  bind_rows(out) |> mutate(unit = unit)
}

# "a-b x c-d cm": returns list(len =, wid =). The first dimension is length;
# record that assumption in a metadata question. The unit comes from the end.
# A leading "to" applies to both dimensions, as in flora_dim_rows() ("to 9 x
# 1.5 cm": two maxima; Jaman_2020 p. 83), but not after a number ("5 to 9").
flora_parse_dims <- function(s) {
  s2 <- flora_drop_asides(s)
  m <- str_match(
    s2,
    paste0(
      "((?:(?<![\\d.]\\s)\\bto\\s)?\\(?[\\d.\u2013()c ]+?)\\s?\u00d7\\s?",
      "(\\(?[\\d.\u2013()c ]+?)\\s?(mm|cm|m)\\b"
    )
  )
  if (is.na(m[1, 1])) {
    return(NULL)
  }
  if (str_detect(m[, 2], "^to [\\dc(]") && !str_detect(m[, 3], "^\\s*c\\.")) {
    m[, 3] <- paste("to", str_squish(m[, 3]))
  }
  a <- flora_parse_range(paste0(str_squish(m[, 2]), " ", m[, 4]))
  b <- flora_parse_range(paste0(str_squish(m[, 3]), " ", m[, 4]))
  # one side can be a range printed backwards ("25–29 × 2.2–2 mm", Cheek_2012)
  if (is.null(a) && is.null(b)) {
    return(NULL)
  }
  list(len = flora_num_rows(a, m[, 4]), wid = flora_num_rows(b, m[, 4]))
}

# Dimension grabber for flora_dim_rows(): "a × b unit" or "a × b × c unit"
# (length, width, thickness; the third part goes to fruit_height /
# seed_height). Each part may carry "(a–)", "c.", "to" and "(–d)". Text must
# already use en dashes and "×". Moved from data/Hou_2000 and Beentje_2023.
# `part` is one value or range, with no capturing group; a dataset passes its
# own (`rng`) where it reads more ("up to", Mabberley_2007; "5 – 8",
# Jones_1995).
.flora_dim_part <- paste0(
  "(?:\\(",
  .flora_num,
  "–\\)\\s?)?(?:to\\s(?:c\\.\\s?)?|c\\.\\s?)?",
  .flora_num,
  "(?:–",
  .flora_num,
  ")?(?:\\s?\\(–",
  .flora_num,
  "\\))?"
)
flora_grab_dims <- function(x, part = .flora_dim_part) {
  p <- part
  m <- str_match(
    x,
    paste0(
      "(",
      p,
      ")\\s?×\\s?(",
      p,
      ")(?:\\s?×\\s?(",
      p,
      "))?",
      "\\s?(mm|cm|m)\\b"
    )
  )
  if (is.na(m[1, 1])) {
    return(NULL)
  }
  parts <- m[1, 2:4]
  list(raw = m[1, 1], parts = parts[!is.na(parts)], unit = m[1, 5])
}

# The first "<value or range> <unit> <keyword>" in x ("2–4 cm long"), or NA.
# `keyword` is a regex ("(tall|high)\\b"); `part` as in flora_grab_dims().
flora_grab <- function(x, keyword, part = .flora_dim_part) {
  str_extract(x, paste0(part, "\\s?(mm|cm|m)\\b\\s?", keyword))
}

# ---- categorical dictionary ------------------------------------------------------------

# Dictionary CSV columns: trait, term_regex, level, source, note. Row order is
# priority within a trait.
flora_load_dict <- function(file) {
  d <- read_csv(file, col_types = cols(.default = "c"), na = character())
  split(d, factor(d$trait, levels = unique(d$trait))) |>
    map(\(x) set_names(x$level, x$term_regex))
}

# A commonness word qualifies the unqualified chunks after it in a list of
# alternatives: "petals mostly green, white or yellow, sometimes orange, red
# or purple" (Annonaceae, Turner_2014 p. 1). The list is the run of chunks
# that score this trait, up to the next qualified chunk, and it must end in
# an "or" alternative. Not carried: past a chunk with no term of the trait
# ("Flowers usually bisexual, ..., petals white", Coode_2018), or to a list
# with no "or" ("base often unequal, rounded to broadly cuneate",
# Kochummen_1995; "often sulcate ..., finally ... glabrous", Coode_2018).
# `ci` and `cq` are the chunk index and own qualifier of each matched term.
.flora_carry_qual <- function(chunks, ci, cq) {
  n <- length(chunks)
  matched <- seq_len(n) %in% ci
  own <- rep(NA_character_, n)
  own[ci] <- cq
  eff <- own
  for (i in which(!is.na(own))) {
    j <- i + 1
    # a chunk starting "some ..." is its own alternative ("base mostly
    # cuneate, some broadly cuneate or even rounded", Coode_2018 p. 85)
    while (
      j <= n &&
        matched[j] &&
        is.na(own[j]) &&
        !str_detect(chunks[j], "^(?i)some\\b")
    ) {
      j <- j + 1
    }
    if (j - 1 > i && str_detect(chunks[j - 1], "\\bor\\b")) {
      eff[(i + 1):(j - 1)] <- own[i]
    }
  }
  eff[ci]
}

# A commonness word before "with" governs only the phrase after it: "leaves
# opposite-decussate sometimes with dark spots" (Kochummen_1995_2 p. 114)
# leaves "opposite" unqualified. The same holds before a size: "tree rarely to
# 30 m high" (Alphitonia excelsa, Schirarend_1995 p. 308).
.flora_qual_with_re <- paste0(
  "(?i)\\b(",
  paste(flora_qual_words, collapse = "|"),
  ") (with(out)?\\b|(up )?to (c\\. ?)?\\d)"
)
# Score one clause for one trait. Alternatives split on commas, before
# "<commonness word> with" or "... to <number>", and on "or/and/to/but
# <commonness word>". Values keep text order. Any commonness word moves that
# chunk to its own row; the unqualified chunk then becomes `usually`, unless the
# other state is the commoner one ("or more often epiphytic", Ilex spicata,
# Andrews_2002 p. 23; "terminal but mostly axillary", Syzygium, Ashton_2011) and
# no state is rarer.
# A chunk holding a hedge word is skipped. With `negation_re`, a term with a
# negation word before it in its chunk gets no level, unless its level matches
# flora_absence_level_re. Returns one row per commonness qualifier: cq,
# trait_value (source terms), trait_value_clean (levels), trait.
flora_score_cat <- function(txt, trait, dict, negation_re = NULL) {
  # "caudate or more rarely long acuminate" (Kopsia larutensis,
  # Middleton_2011_2 p. 66)
  txt <- str_replace_all(txt, "(?i)\\bmore rarely\\b", "rarely")
  d <- dict[[trait]]
  chunks <- unlist(str_split(
    txt,
    paste0(
      ",\\s*|\\s(?=(or|and|to|but) (",
      paste(flora_qual_words, collapse = "|"),
      ")\\b)|(?<!\\b(?:or|and|to|but|less|more|very))\\s(?=",
      .flora_qual_with_re,
      ")"
    )
  ))
  out <- list()
  for (ci in seq_along(chunks)) {
    ch <- chunks[ci]
    if (str_detect(ch, flora_hedge_re)) {
      next
    }
    q <- str_match(str_to_lower(ch), flora_qual_re)[, 2]
    work <- ch
    # pass 2 scores what is left with "sub" prefixes masked (flora_sub_re);
    # `shown` is `work` unmasked, for the source term
    for (pass in 1:2) {
      shown <- work
      if (pass == 2) {
        work <- .flora_sub_mask(work)
        if (work == shown) break
      }
      for (k in seq_along(d)) {
        repeat {
          loc <- str_locate(work, regex(names(d)[k], ignore_case = TRUE))
          if (is.na(loc[1, 1])) {
            break
          }
          # the term includes its "sub" prefix, also when a row without a word
          # boundary matched inside "subcordate" in pass 1
          masked <- .flora_sub_mask(shown)
          while (
            loc[1, 1] > 1 &&
              str_sub(masked, loc[1, 1] - 1, loc[1, 1] - 1) == "~"
          ) {
            loc[1, 1] <- loc[1, 1] - 1
          }
          # an empty match would loop forever
          if (loc[1, 2] < loc[1, 1]) {
            stop("Dictionary term_regex matches empty text: ", names(d)[k])
          }
          level <- d[[k]]
          varies <- FALSE
          if (
            !is.null(negation_re) &&
              level != "" &&
              !str_detect(level, flora_absence_level_re)
          ) {
            before <- str_remove(str_sub(ch, 1, loc[1, 1] - 1), "^.*\\bbut\\b")
            varies <- str_detect(
              before,
              regex(flora_varies_re, ignore_case = TRUE)
            )
            before <- str_remove_all(
              before,
              regex(flora_varies_re, ignore_case = TRUE)
            )
            varies <- varies ||
              str_detect(str_sub(ch, loc[1, 2] + 1), flora_or_not_re)
            if (
              str_detect(before, regex(negation_re, ignore_case = TRUE)) ||
                str_detect(before, regex(flora_hardly_re, ignore_case = TRUE))
            ) {
              level <- ""
              varies <- FALSE
            }
          }
          out[[length(out) + 1]] <- tibble(
            ci = ci,
            pos = loc[1, 1],
            term = str_sub(shown, loc[1, 1], loc[1, 2]),
            level = level,
            cq = q,
            varies = varies
          )
          str_sub(work, loc[1, 1], loc[1, 2]) <- strrep(
            "#",
            loc[1, 2] - loc[1, 1] + 1
          )
          str_sub(shown, loc[1, 1], loc[1, 2]) <- strrep(
            "#",
            loc[1, 2] - loc[1, 1] + 1
          )
        }
      }
    }
  }
  if (!length(out)) {
    return(NULL)
  }
  out <- bind_rows(out)
  out$cq <- .flora_carry_qual(chunks, out$ci, out$cq)
  other_commoner <- any(
    str_detect(
      out$cq,
      "^(more |mostly|generally|typically)"
    ),
    na.rm = TRUE
  ) &&
    !any(str_detect(out$cq, "rarely|seldom|some|occas|less"), na.rm = TRUE)
  # "axillary and usually also terminal" (Chilocarpus obtusifolius,
  # Middleton_2011_2 p. 48): an added state, so the first takes no word
  added <- any(str_detect(chunks, "(?i)^and [a-z ]+ also\\b"))
  out <- out |>
    arrange(ci, pos) |>
    mutate(
      term = str_replace_all(str_to_lower(term), " ", "_"),
      cq = if (!all(is.na(cq)) && !other_commoner && !added) {
        coalesce(cq, "usually")
      } else {
        cq
      }
    )
  res <- out |>
    group_by(cq) |>
    summarise(
      trait_value = paste(unique(term), collapse = " "),
      # Split multi-level rows ("rounded acute") so a repeated level is dropped.
      trait_value_clean = paste(
        unique(unlist(str_split(level[level != ""], " "))),
        collapse = " "
      ),
      first = min(ci * 1000 + pos),
      .groups = "drop"
    ) |>
    arrange(cq != "usually" | is.na(cq), first) |>
    mutate(trait = trait) |>
    select(-first)
  # terms a blank row claimed in context ("greenish" in "greenish white"), for
  # flora_cat_rows(), which looks terms up again one by one
  attr(res, "blank_terms") <- unique(out$term[out$level == ""])
  # terms after "with or without" or before "or not", for the note in
  # flora_cat_rows()
  attr(res, "varies_terms") <- unique(out$term[out$varies])
  res
}

# ---- row helpers shared by the clause parsers ------------------------------------
#
# Moved from data/Adema_1996 and data/Soepadmo_2000 raw/build_trait_data.R.
# Dataset-local pieces stay arguments: the dictionary (`dict`), the dimension
# grabber (`grab_dims`), entity (`em`), `notes` and the commonness text
# (`cq_text`). Datasets bind them in one-line wrappers named num_rows(),
# dim_rows(), cat_rows(), count_rows() and term_level().

# One trait_data row. `raw` is trait_value_raw.
flora_row <- function(
  trait,
  value,
  clean = value,
  vt = "mode",
  unit = NA_character_,
  cq = NA_character_,
  em = NA_character_,
  notes = NA_character_,
  raw
) {
  tibble(
    trait,
    trait_value = as.character(value),
    trait_value_clean = as.character(clean),
    value_type = vt,
    unit,
    cq,
    entity_measured = em,
    notes,
    trait_value_raw = raw
  )
}

# "less than 5" makes the value a maximum and "more than 5" a minimum; "not
# more than 1 mm" is a maximum; "to 15 m tall and 25 cm" and "to 20 m tall, 20
# cm" (Fagraea blumei, Wong_1996 p. 202) make the second size a maximum.
# "at least 7" is a minimum, but "to at least 12" is the largest seen, so a
# maximum. Open-ended counts ("10+") are minimums. NA without such words before `value`.
.flora_than <- function(text, value) {
  if (
    str_detect(
      text,
      paste0("(?i)\\bto [\\d.]+ m (tall|high)(,| and|, and) ", value, " cm")
    )
  ) {
    return("maximum")
  }
  least <- str_match(
    str_to_lower(text),
    paste0("(\\bto )?\\bat least (?:c\\. ?)?", value, "(?![\\d.]\\d|\\d)")
  )
  if (!is.na(least[1])) {
    return(if (is.na(least[2])) "minimum" else "maximum")
  }
  # "as small as 1.5 mm" (Blumea riparia, Beentje_2021 p. 40), "10+ florets",
  # "60 to several hundred"
  if (
    str_detect(
      str_to_lower(text),
      paste0(
        "\\bas (small|short|few|little) as (c\\. ?)?([\\d.]+ [x\u00d7] )?",
        value,
        "(?![\\d.]\\d|\\d)|(?<![\\d.])",
        value,
        "(\\+(?!\\w)|( to |\u2013|--)(many|several|numerous)\\b)"
      )
    )
  ) {
    return("minimum")
  }
  m <- str_match(
    str_to_lower(text),
    paste0(
      "(\\bnot? )?\\b(?:(less|thinner|shorter|smaller|fewer)|",
      "more|thicker|longer|larger|wider) than (?:c\\. ?)?",
      value,
      "(?![\\d.]\\d|\\d)"
    )
  )
  if (is.na(m[1])) {
    NA_character_
  } else if (is.na(m[2]) == is.na(m[3])) {
    "minimum"
  } else {
    "maximum"
  }
}

# "4\u20136(or more)", "8 or more", "100 cm diameter (or more)" and "5 to more
# than 100" have no upper limit: a range keeps its minimum, a single value
# becomes one.
.flora_or_more <- function(n, text) {
  top <- max(n$value)
  open <- str_detect(
    text,
    paste0(
      "(?i)(?<![\\d.])",
      top,
      "(\\s?(mm|cm|m))?(",
      "(\\s[a-z]+)?\\s?\\(?or more\\b(?! (or less|rarely|often)\\b)|",
      " to more than \\d)"
    )
  )
  if (!open) {
    return(n)
  }
  n |>
    filter(nrow(n) == 1 | value < top) |>
    mutate(value_type = if_else(value_type == "mean", "minimum", value_type))
}

# Rows for one measurement string ("2-2.5 cm") via flora_parse_range() and
# flora_num_rows(). `cq_text` supplies the commonness word and the wording that
# bounds a single value (.flora_than()). `wide_bounds = TRUE` (Adema_1996) also
# reads "to c. N", "up to N" and "N or fewer" as maximum, and "N ... or
# longer/more/wider" as minimum.
flora_value_rows <- function(
  trait,
  raw,
  em = NA_character_,
  notes = NA_character_,
  cq_text = raw,
  wide_bounds = FALSE
) {
  r <- flora_parse_range(raw)
  if (is.null(r) || is.na(r$unit)) {
    return(NULL)
  }
  lc <- str_to_lower(cq_text)
  q <- str_match(lc, flora_qual_re)[, 2]
  n <- flora_num_rows(r)
  if (nrow(n) == 1 && n$value_type == "mean") {
    if (wide_bounds) {
      v <- format(r$lo, drop0trailing = TRUE)
      if (
        str_detect(
          lc,
          paste0(
            "(to c\\.\\s?|less than |up to )",
            v,
            "\\b|\\b",
            v,
            "[^,;]*or (fewer|less)\\b"
          )
        )
      ) {
        n$value_type <- "maximum"
      } else if (
        str_detect(lc, paste0("\\b", v, "[^,;]*or (longer|more|wider)\\b"))
      ) {
        n$value_type <- "minimum"
      }
    } else {
      n$value_type <- coalesce(.flora_than(lc, r$lo), n$value_type)
    }
  }
  .flora_or_more(n, cq_text) |>
    # "0-1.7 mm" means the part can be absent; zero is not a size
    filter(value > 0) |>
    mutate(cq = if_else(is.na(cq) & !is.na(q), q, cq)) |>
    pmap_dfr(\(value, value_type, cq, unit) {
      flora_row(trait, value, value, value_type, unit, cq, em, notes, raw)
    })
}

# Units of the traits in config/traits.yml, read on first use
delayedAssign(
  ".flora_units",
  map(yaml::read_yaml("config/traits.yml")$traits$elements, "units")
)

# Rows for a count ("4-5"). `unit` is the trait's own unit unless set:
# "{count}", or "{count}/{count}" for seeds per fruit. A commonness word
# of `cq_text` (default the clause) before its first digit and outside
# parentheses qualifies the rows: "generally single-flowered, occasionally
# 2-flowered" gives two keys, not a duplicate (Turner_2014). A later word
# qualifies another value ("stamens 8 (rarely fewer)", "ovary 2- rarely
# 3-locular"; Adema_1996).
flora_count_rows <- function(
  trait,
  raw,
  value_txt,
  em = NA_character_,
  notes = NA_character_,
  unit = .flora_units[[trait]] %||% "{count}",
  cq_text = raw
) {
  r <- flora_parse_range(paste(value_txt, "mm"))
  # "ray florets 2- to 3-dentate" (Sphagneticola calendulacea, Beentje_2021
  # p. 114) and "in 2 rows" count teeth and rows, not flowers; "3-flowered,
  # bracts 3-lobed" still counts flowers
  not_flowers <- paste0(
    "(\\d+[- ]{0,2}(to|or) )?\\d+[- ]{0,2}",
    "(dentate|denticulate|toothed|lobed|seriate|rows?\\b)"
  )
  if (
    is.null(r) ||
      (trait == "flowers_per_inflorescence" &&
        str_detect(cq_text, not_flowers) &&
        !str_detect(str_remove_all(cq_text, not_flowers), "\\d"))
  ) {
    return(NULL)
  }
  lead <- str_remove(
    str_remove_all(str_to_lower(cq_text), "\\([^)]*\\)"),
    "\\d.*$"
  )
  q <- str_match(lead, flora_qual_re)[, 2]
  n <- flora_num_rows(r)
  # "fascicles to 8-flowered" (Palaquium majas, Chai_2002): the caller's
  # `value_txt` is the bare number
  if (identical(n$value_type, "mean")) {
    if (
      str_detect(
        cq_text,
        paste0("(?<![\\d)] )\\bto (c\\. )?", n$value, "(?![\\d.])")
      )
    ) {
      n$value_type <- "maximum"
    } else {
      n$value_type <- coalesce(.flora_than(cq_text, n$value), n$value_type)
    }
  }
  .flora_or_more(n, cq_text) |>
    mutate(cq = if_else(is.na(cq) & !is.na(q), q, cq)) |>
    pmap_dfr(\(value, value_type, cq, unit_) {
      flora_row(trait, value, value, value_type, unit, cq, em, notes, raw)
    })
}

# Rows for "a x b (x c) unit". `traits_k` names the trait of each dimension (NA
# skips one); `grab_dims` is the dataset's grabber, returning list(parts, unit,
# raw) or NULL. A leading "to" or "c." applies to every dimension. With
# `raw_whole = TRUE` trait_value_raw is the whole text, not the one dimension.
flora_dim_rows <- function(
  traits_k,
  raw_text,
  grab_dims,
  em = NA_character_,
  cq_text = raw_text,
  raw_whole = FALSE,
  wide_bounds = FALSE
) {
  d <- grab_dims(raw_text)
  if (is.null(d)) {
    return(NULL)
  }
  labels <- c("length", "width", "height")
  lead <- str_extract(d$parts[1], "^(to (c\\. ?)?|c\\.\\s?)")
  if (!is.na(lead)) {
    d$parts[-1] <- if_else(
      str_detect(d$parts[-1], "^(to |c\\.)"),
      d$parts[-1],
      paste0(lead, d$parts[-1])
    )
  }
  rows <- map_dfr(seq_along(d$parts), \(k) {
    if (is.na(traits_k[k])) {
      return(NULL)
    }
    part <- paste(str_squish(d$parts[k]), d$unit)
    if (is.null(flora_parse_range(part))) {
      # one dimension printed backwards stays, unmapped, beside the other
      return(flora_row(
        NA_character_,
        NA_character_,
        notes = paste0(
          "UNMAPPED: ",
          str_remove(traits_k[k], "_(length|width|height|diameter)$"),
          " | size | range printed with minimum above maximum"
        ),
        raw = part
      ))
    }
    out <- flora_value_rows(
      traits_k[k],
      part,
      em,
      paste0(
        "Dimension ",
        k,
        " of '",
        d$raw,
        "' interpreted as ",
        labels[k],
        "."
      ),
      cq_text,
      wide_bounds = wide_bounds
    )
    if (raw_whole && !is.null(out)) {
      out$trait_value_raw <- raw_text
    }
    out
  })
  if (nrow(rows) && all(is.na(rows$trait))) NULL else rows
}

# Level of one matched source term (as written by flora_score_cat()). All
# dictionary rows of the trait are tested in one vectorised call; the first row
# that matches wins, so row order stays the priority.
flora_term_level <- function(trait, term, dict) {
  d <- dict[[trait]]
  t <- str_replace_all(term, "_", " ")
  hit <- which(str_detect(t, paste0("(?i)", names(d))))
  if (!length(hit)) {
    hit <- which(str_detect(.flora_sub_mask(t), paste0("(?i)", names(d))))
  }
  if (length(hit)) d[[hit[1]]] else ""
}

# Categorical rows for one clause. Options keep the dataset-local behaviour:
#   weak_re             clauses matching it are not scored (Adema_1996)
#   rare_words          "X and <word> Y": Y is rarer, so X gets no `usually`
#   lead_exceptionally  "exceptionally ..." at the start sets cq
#   keep_unmapped       keep a row when no matched term has a level (Adema_1996)
#   negation_re         a term after one of these words in its chunk is not
#                       scored ("without buttresses"); NULL turns it off
flora_cat_rows <- function(
  trait,
  x,
  dict,
  em = NA_character_,
  weak_re = NULL,
  rare_words = c("sometimes", "rarely", "occasionally"),
  lead_exceptionally = FALSE,
  keep_unmapped = FALSE,
  negation_re = flora_negation_re
) {
  if (
    str_detect(x, flora_hedge_re) ||
      (!is.null(weak_re) && str_detect(str_to_lower(x), weak_re))
  ) {
    return(NULL)
  }
  txt <- x
  if (trait == "flower_colour") {
    # "white with a red 'eye'" (Kopsia deverrei, Middleton_2011_2 p. 60) is
    # white
    txt <- str_remove_all(
      txt,
      "(?i) with an? [^;]*?\\beye\\b['\u2019\u201d\"]?"
    )
  }
  s <- flora_score_cat(txt, trait, dict, negation_re)
  if (is.null(s)) {
    return(NULL)
  }
  # trait_value keeps every source term that maps to a level, so the copy-down
  # check sees each alternative; levels are kept once.
  out <- s |>
    filter(trait_value_clean != "") |>
    pmap_dfr(\(cq, trait_value, trait_value_clean, trait) {
      terms <- str_split_1(trait_value, " ")
      lv <- map_chr(terms, \(t) flora_term_level(trait, t, dict))
      # shortcut: a term blanked in one chunk is blanked in all chunks of x;
      # track per-chunk positions if a clause ever repeats the term unblocked
      lv[terms %in% attr(s, "blank_terms")] <- ""
      keep <- lv != ""
      if (!keep_unmapped && !any(keep)) {
        return(NULL)
      }
      flora_row(
        trait,
        paste(terms[keep], collapse = " "),
        paste(unique(lv[keep]), collapse = " "),
        cq = cq,
        em = em,
        notes = if (any(terms[keep] %in% attr(s, "varies_terms"))) {
          paste0(
            "Source says '",
            if (str_detect(x, regex(flora_varies_re, ignore_case = TRUE))) {
              "with or without"
            } else {
              "or not"
            },
            "': present in some plants only."
          )
        } else {
          NA_character_
        },
        raw = x
      )
    })
  if (!nrow(out)) {
    return(if (keep_unmapped) out else NULL)
  }
  # "plane or sometimes plane": alternatives with one level are one value
  if (nrow(out) > 1 && n_distinct(out$trait_value_clean) == 1) {
    terms <- unique(unlist(str_split(out$trait_value, " ")))
    out <- out[1, ] |>
      mutate(trait_value = paste(terms, collapse = " "), cq = NA_character_)
  }
  # "terminal and sometimes axillary": the added state is rarer, the first is
  # not an alternative to it, so it gets no `usually`
  lx <- str_to_lower(x)
  rare_re <- paste0("\\band (", paste(rare_words, collapse = "|"), ")\\b")
  if (str_detect(lx, rare_re) && !str_detect(lx, "\\busually\\b")) {
    out$cq[out$cq %in% "usually"] <- NA_character_
  }
  # "exceptionally" is not a shared qualifier word
  if (lead_exceptionally && str_detect(lx, "^(or |and )?exceptionally\\b")) {
    out$cq <- coalesce(out$cq, "exceptionally")
  }
  out
}

# Position and kind of an inflorescence in separate rows, so that the commonness
# word of one does not reach the other ("cymes, typically axillary, less often
# terminal", Convolvulaceae, Staples_2015 p. 55). The kind takes no word when the
# clause has two positions and one kind ("axillary and rarely terminal cymes",
# Willughbeia, Middleton_2011_2 p. 102). `d` is a table of flora_row() rows.
# flora_merge_duplicate_keys() joins the two again when both are unqualified.
flora_split_position <- function(d) {
  pos_re <- "^(axillary|terminal)$"
  take <- \(x, pos) {
    w <- str_split_1(x, " ")
    paste(w[str_detect(w, pos_re) == pos], collapse = " ")
  }
  d$position <- d$trait %in%
    "inflorescence_type" &
    str_detect(d$trait_value_clean, "axillary|terminal")
  both <- d$position &
    str_detect(
      d$trait_value_clean,
      "cyme|corymb|head|panicle|raceme|solitary|spike|umbel"
    )
  kinds <- d[both, ]
  kinds$position <- FALSE
  for (v in c("trait_value", "trait_value_clean")) {
    kinds[[v]] <- map_chr(kinds[[v]], take, pos = FALSE)
    d[[v]][both] <- map_chr(d[[v]][both], take, pos = TRUE)
  }
  one_kind <- map_lgl(kinds$trait_value_raw, \(x) {
    sum(d$position & d$trait_value_raw == x) > 1 &&
      sum(kinds$trait_value_raw == x) == 1 &&
      !any(
        d$trait %in% "inflorescence_type" & !d$position & d$trait_value_raw == x
      )
  })
  kinds$cq[one_kind] <- NA_character_
  bind_rows(d, kinds)
}

#' Month calendar from flowering or fruiting text
#'
#' Reads the months named in a phenology clause ("Flowering in March--May
#' and September", "fruiting from November to February") as a 12-character
#' `y`/`n` string, January first. A dash, "to" or "-" between two months
#' joins them into a span, wrapping past December, as does "between March and
#' May"; "through" and "until" read as "to". "Every month except February"
#' gives the other eleven. "Throughout the year", "(the whole) year round", "year-round" or
#' "all (the) year" give every month. Seasons are
#' never converted (standing rule "Tropical, aseasonal"); a clause with no
#' month gives `NA`, and so does "not throughout the year". Short names
#' ("Mar.") are read. Split a clause with a qualified part ("mainly in
#' March--May") before calling, so each part gets its own row.
#'
#' @param x one clause.
#' @return A `y`/`n` string of length 12, or `NA_character_`.
flora_calendar <- function(x) {
  if (
    str_detect(
      x,
      "(?i)(?<!\\bnot )(throughout the year|year[- ]round|all (the )?year)"
    )
  ) {
    return(strrep("y", 12))
  }
  months <- month.name
  x <- str_replace_all(
    x,
    set_names(months, paste0("\\b", month.abb, "\\b\\.?")) |>
      c("\\bSept\\b\\.?" = "September")
  )
  month_re <- paste(months, collapse = "|")
  # "every month except February and April" (Xenostegia tridentata,
  # Staples_2015 p. 198)
  except <- str_match(x, "(?i)every month except (.*)")[, 2]
  if (!is.na(except)) {
    cal <- flora_calendar(except)
    return(if (is.na(cal)) cal else chartr("yn", "ny", cal))
  }
  # "September through March" (Argyreia kunstleri, Staples_2015 p. 75)
  x <- str_replace_all(
    x,
    paste0("\\b(through|until) (?=", month_re, ")"),
    "to "
  )
  # "between September and February" is a span (Soepadmo_2000)
  x <- str_replace_all(
    x,
    paste0("between (", month_re, ") and (", month_re, ")"),
    "\\1\u2013\\2"
  )
  tok <- str_extract_all(
    x,
    paste0(month_re, "|–|-|\\bto\\b|,|\\band\\b")
  )[[1]]
  on <- rep(FALSE, 12)
  last <- NA
  joining <- FALSE
  for (t in tok) {
    if (t %in% months) {
      m <- match(t, months)
      if (joining && !is.na(last)) {
        span <- if (m >= last) last:m else c(last:12, 1:m)
        on[span] <- TRUE
      }
      on[m] <- TRUE
      last <- m
      joining <- FALSE
    } else {
      joining <- t %in% c("–", "-", "to")
    }
  }
  if (!any(on)) NA_character_ else paste(if_else(on, "y", "n"), collapse = "")
}

# ---- organ labels and scorers of the clause parsers ------------------------------
# From the DeWilde_2018 / DeWilde_2000 parsers, which split a description into
# sentences (one organ each), ";" pieces and "," chunks; a chunk takes the
# organ label it starts with. Tables are tried in order (first match wins), so
# a family puts its own rows first: bind_rows(family_rows, flora_part_organs).

# Sentence organs (the description order of the FPM guide)
flora_sent_organs <- tribble(
  ~organ            , ~re                                                                                                                                                     ,
  "habit"           , "^((small|medium|medium-sized|big|large|slender|usually a|or|to|and) )*(trees?|treelets?|shrubs?)\\b|^(dioecious|monoecious)\\b|^(stem|stilt roots)\\b" ,
  # "Bark of twig not flaky" (DeWilde_2000, H. xanthina subsp. macrophylla)
  "twigs"           , "^(young |older )?twigs?|^bark of (the )?twigs?"                                                                                                        ,
  "bark"            , "^bark"                                                                                                                                                 ,
  "leaf bud"        , "^(terminal )?leaf buds?"                                                                                                                               ,
  "leaves"          , "^leaves|^leaf\\b(?! buds?)"                                                                                                                            ,
  "inflorescences"  , "^(male |female )?inflorescences?"                                                                                                                      ,
  "infructescences" , "^infructescences?"                                                                                                                                     ,
  "male flowers"    , "^male (flowers?|buds?)\\b"                                                                                                                             ,
  "female flowers"  , "^female (flowers?|buds?)\\b"                                                                                                                           ,
  "flowers"         , "^flowers?\\b"                                                                                                                                          ,
  "fruits"          , "^fruits?\\b"                                                                                                                                           ,
  "seeds"           , "^seeds?\\b"
)
# Piece and chunk labels inside a sentence
flora_part_organs <- tribble(
  ~organ                  , ~re                                                                                                                                                          ,
  "bole"                  , "^bole\\b"                                                                                                                                                   ,
  "buttresses"            , "^((often|sometimes|occasionally|occasional|mostly) )?((with|without|with or without) )?((a few|few) )?((small|short|low|weak|thick|plank|steep) )*buttress" ,
  "stilt roots"           , "^((often|sometimes|occasionally|mostly) )?((with|without|with or without) )?((a few|few) )?((small|short|low|weak) )*stilt[ -]roots"                        ,
  "crown"                 , "^crown\\b"                                                                                                                                                  ,
  "sapwood"               , "^sapwood"                                                                                                                                                   ,
  "heartwood"             , "^heartwood"                                                                                                                                                 ,
  "inner bark"            , "^inner bark"                                                                                                                                                ,
  "sap"                   , "^sap\\b"                                                                                                                                                    ,
  "bark"                  , "^(outer )?bark"                                                                                                                                             ,
  "lenticels"             , "^lenticels?\\b"                                                                                                                                             ,
  "petiole"               , "^petioles?\\b"                                                                                                                                              ,
  "lamina"                , "^(lamina|blades?)\\b"                                                                                                                                       ,
  "upper surface"         , "^upper (leaf )?surface\\b"                                                                                                                                  ,
  "lower surface"         , "^lower (leaf )?surface\\b"                                                                                                                                  ,
  "base"                  , "^bases?\\b"                                                                                                                                                 ,
  "margin"                , "^margins?\\b"                                                                                                                                               ,
  "apex"                  , "^(apex|apices)\\b"                                                                                                                                          ,
  "midrib"                , "^midribs?\\b"                                                                                                                                               ,
  "lateral veins"         , "^lateral (leaf )?veins?\\b"                                                                                                                                 ,
  "interarching veins"    , "^interarching veins\\b"                                                                                                                                     ,
  "intercostal veins"     , "^(intercostal|secondary|tertiary) (venation|veins)|^venation\\b|^reticulation\\b|^veins\\b"                                                                 ,
  "dots"                  , "^dots\\b"                                                                                                                                                   ,
  "leaf bud"              , "^(terminal )?leaf buds?\\b"                                                                                                                                 ,
  # "Inflorescences ...; males 4--18 x 3--7 cm, ...; females 2--6 cm long"
  "male inflorescences"   , "^(in )?male inflorescences?\\b|^in male\\b|^males\\b"                                                                                                       ,
  "female inflorescences" , "^(in )?female inflorescences?\\b|^in female\\b|^females\\b"                                                                                                 ,
  "peduncle"              , "^peduncles?\\b"                                                                                                                                             ,
  "short shoot"           , "^short shoots?\\b"                                                                                                                                          ,
  "basal cataphylls"      , "^basal cataphylls?\\b"                                                                                                                                      ,
  "bracts"                , "^bracts?\\b"                                                                                                                                                ,
  "bracteole"             , "^bracteoles?\\b"                                                                                                                                            ,
  "pedicel"               , "^pedicels?\\b"                                                                                                                                              ,
  "bud"                   , "^(male |female )?buds?\\b"                                                                                                                                  ,
  "perianth"              , "^perianths?\\b"                                                                                                                                             ,
  "lobes"                 , "^lobes\\b"                                                                                                                                                  ,
  "tube"                  , "^tube\\b"                                                                                                                                                   ,
  "androecium"            , "^androecium\\b"                                                                                                                                             ,
  "staminal disc"         , "^staminal disc\\b"                                                                                                                                          ,
  "synandrium"            , "^synandrium\\b"                                                                                                                                             ,
  "androphore"            , "^androphore\\b"                                                                                                                                             ,
  "anther locules"        , "^(anther )?locules\\b"                                                                                                                                      ,
  "anthers"               , "^anthers?\\b"                                                                                                                                               ,
  "staminal column"       , "^staminal column\\b"                                                                                                                                        ,
  "column"                , "^(central )?column\\b"                                                                                                                                      ,
  "connective"            , "^connectives?\\b"                                                                                                                                           ,
  "disc"                  , "^disc\\b"                                                                                                                                                   ,
  "ovary"                 , "^ovar(y|ies)\\b"                                                                                                                                            ,
  "style"                 , "^styles?\\b"                                                                                                                                                ,
  "stigma"                , "^stigmas?\\b"                                                                                                                                               ,
  "ovule"                 , "^ovules?\\b"                                                                                                                                                ,
  "pericarp"              , "^(dry )?pericarps?\\b"                                                                                                                                      ,
  "aril"                  , "^arils?\\b"                                                                                                                                                 ,
  "stalk"                 , "^stalks?\\b"                                                                                                                                                ,
  "testa"                 , "^testa\\b"                                                                                                                                                  ,
  "endosperm"             , "^endosperm\\b"                                                                                                                                              ,
  "embryo"                , "^embryo\\b"                                                                                                                                                 ,
  "cotyledons"            , "^cotyledons?\\b"
)
flora_match_organ <- function(x, tab) {
  x <- str_to_lower(str_remove(x, "^(and|or|but|the) "))
  hit <- which(str_detect(x, tab$re))
  if (length(hit)) tab$organ[hit[1]] else NA_character_
}

flora_hair_re <- paste0(
  "pubescen|tomentose|tomentum|tomentellous|hairy|hairs|hirsut|pilose|",
  "villous|villose|sericeous|velutinous|woolly|puberul|setose|strigose|\\blanate|",
  "indumentum|scurfy|felty|velvety"
)
flora_age_re <- paste0(
  "glabrescent|when young|young|initially|at first|becoming|soon|",
  "when mature|with age|\\blater\\b|older|shed"
)

# Length, width and diameter of one organ ("bud ..., 1.5--1.6 mm long,
# 1.3--1.4 mm wide"; "Male buds 1--1.5 mm diameter"). A dimension pair
# ("a x b mm") wins. `part` is the family's range regex, as in
# flora_grab_dims(); an NA trait is not scored.
flora_size_rows <- function(
  len_trait,
  wid_trait,
  x,
  part = .flora_dim_part,
  em = NA_character_,
  notes = NA_character_
) {
  grab_dims <- \(y) flora_grab_dims(y, part)
  if (!is.null(grab_dims(x))) {
    return(flora_dim_rows(c(len_trait, wid_trait), x, grab_dims, em = em))
  }
  out <- list()
  l <- flora_grab(x, "long", part)
  if (!is.na(l) && !is.na(len_trait)) {
    out[[1]] <- flora_value_rows(
      len_trait,
      l,
      em = em,
      notes = notes,
      cq_text = x
    )
  }
  w <- flora_grab(x, "(wide|broad)", part)
  if (!is.na(w) && !is.na(wid_trait)) {
    out[[2]] <- flora_value_rows(
      wid_trait,
      w,
      em = em,
      notes = notes,
      cq_text = x
    )
  }
  d <- flora_grab(x, "(in )?diam(eter|\\.)?", part)
  if (!is.na(d) && !is.na(wid_trait)) {
    dn <- paste(
      c(notes[!is.na(notes)], "Diameter scored as width (skill step 4)."),
      collapse = " "
    )
    out[[3]] <- flora_value_rows(
      wid_trait,
      str_remove(d, "\\s?(in )?diam.*"),
      em = em,
      notes = dn,
      cq_text = x
    )
  }
  bind_rows(out)
}

# Leaf indumentum is stated per surface ("upper surface ..., glabrous, lower
# surface early glabrescent"): hairy when a surface is hairy, glabrous when
# both are; nothing when a surface is glabrescent or only young leaves are
# described. "Both surfaces glabrous or hairy" (Zanonia, DeWilde_2012 p. 144)
# keeps both states. A lamina called "glabrous" with no surface named is
# glabrous (Alsomitra, p. 65). Chunks of the lamina and surface pieces are read
# in order; `cl_leaf` is the clause table of one leaf sentence (columns organ,
# text, id).
flora_leaf_hairs <- function(cl_leaf) {
  ch <- cl_leaf |>
    filter(
      organ %in%
        c(
          "lamina",
          "upper surface",
          "lower surface",
          "both surfaces",
          "apex",
          "base"
        )
    ) |>
    mutate(
      printed = text,
      text = text |>
        str_remove_all("(?i)\\bmore[- ]or[- ]less ") |>
        # "upper and lower surface hispid" (Mukia maderaspatana, p. 109),
        # "both sides" (Staples_2015)
        str_replace(
          "(?i)\\b(upper and lower surfaces?|both sides)\\b",
          "both surfaces"
        ) |>
        # "hairs on upper surface" (Trichosanthes borneensis, p. 131)
        str_replace("(?i)^(.*) on (upper|lower) surface$", "\\2 surface \\1")
    )
  if (!nrow(ch)) {
    return(NULL)
  }
  surf <- rep(NA_character_, nrow(ch))
  cur <- NA_character_
  for (i in seq_len(nrow(ch))) {
    lx <- str_to_lower(ch$text[i])
    if (str_detect(lx, "^upper surface|\\babove\\b")) {
      cur <- "upper"
    }
    if (str_detect(lx, "^lower surface|\\bbeneath\\b|\\bbelow\\b")) {
      cur <- "lower"
    }
    if (str_detect(lx, "both surfaces")) {
      cur <- "both"
    }
    surf[i] <- cur
  }
  lx <- str_to_lower(ch$text)
  either <- str_detect(
    lx,
    "^both surfaces (glabrous or hairy|hairy or glabrous)$"
  )
  if (any(either)) {
    return(list(
      row = flora_row(
        "leaf_hairs_adult_leaves",
        "glabrous hairy",
        raw = ch$printed[either][1]
      ),
      ids = ch$id[either][1]
    ))
  }
  # no surface named in any chunk: the whole lamina
  bare <- ch$organ == "lamina" & str_detect(lx, "^(laminas? )?glabrous$")
  if (any(bare) && all(is.na(surf))) {
    surf[bare] <- "both"
  }
  h <- str_detect(lx, paste0("glabr|", flora_hair_re)) & !is.na(surf)
  if (!any(h)) {
    return(NULL)
  }
  hx <- lx[h]
  hs <- surf[h]
  # hair scars, hair bases and glabrescence are not a state of the adult surface
  if (
    any(str_detect(
      hx,
      paste0(flora_age_re, "|scar|bases|except|\\bor\\b|sometimes|hedged")
    )) ||
      any(str_detect(hx, flora_qual_re)) ||
      any(str_detect(hx, flora_hedge_re))
  ) {
    return(NULL)
  }
  hairy <- str_detect(hx, flora_hair_re) &
    !str_detect(hx, "^(upper surface |lower surface )?glabrous\\b")
  raw <- paste(ch$printed[h], collapse = ", ")
  if (any(hairy)) {
    return(list(
      row = flora_row("leaf_hairs_adult_leaves", "hairy", raw = raw),
      ids = ch$id[h]
    ))
  }
  if (any(hs == "both") || all(c("upper", "lower") %in% hs)) {
    return(list(
      row = flora_row("leaf_hairs_adult_leaves", "glabrous", raw = raw),
      ids = ch$id[h]
    ))
  }
  NULL
}
