# DeKok_2023: extract traits from the Flora of Peninsular Malaysia Ebenaceae
# treatment (R.P.J. de Kok & C. Puglisi 2023, FPM Series II vol. 10: 7--116).
# Input is the PDF text layer (born-digital), segmented in
# raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/DeKok_2023/raw/trait_data.csv      mapped and unmapped records
#   data/DeKok_2023/raw/unmapped_terms.csv  summary of the unmapped records
#   data/DeKok_2023/raw/taxon_flags.csv     headings processed, rank, flags
#
# Clause parser after Ng_2002 (the TFSS Ebenaceae): each description is split
# into sentences (one organ each), ";" pieces and "," chunks. A piece takes the
# organ it starts with ("lamina", "calyx", "corolla", "stalk"), else the organ
# of its sentence; a chunk takes the part it starts with ("tube", "lobes",
# "apex", "base"), else the part of the chunk before it. Every chunk that
# scores nothing stays as an unmapped row. Later sections are kept one
# sentence per row; flowering and fruiting months are read from the
# "Collected in flower ... and fruit ..." sentence of each Ecology paragraph.
# Keys and figure captions are not read. Names are as printed.
#
# Ebenaceae specifics:
# - One genus (Diospyros) in Peninsular Malaysia. The family and genus
#   descriptions are scored by hand for their unqualified statements (see
#   higher_rows); every other clause stays unmapped.
# - Male and female inflorescences and flowers are kept apart by
#   entity_measured. "4(-5)-merous", or else the calyx lobe number, is scored
#   as flower_perianth_merism (Ng_2002 question 2). Calyx lobe length is
#   flower_sepal_length (Nooteboom_2010 question 2), corolla lobe length is
#   flower_petal_length (DeKok_2023 question 4), and the corolla or corolla
#   tube length is flower_length, all named in entity_measured.
# - The accrescent fruit calyx is not the fruit: its pieces stay unmapped.
#   Fruit stalks and numbers of fruits per cluster are unmapped too.
# - D. oblonga and D. venosa have a species description and described
#   varieties: both are scored, and silent traits of a variety are inherited
#   from the species. D. ferrea and D. lanceifolia have one local variety that
#   carries the description. D. undulata has one local variety
#   (var. cratericalyx) with no description of its own: the species
#   description is scored at species rank and inherited.
# - Colours and surfaces on dried specimens are not scored.
suppressPackageStartupMessages(library(tidyverse))
source("data/DeKok_2023/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_parse.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

id <- "DeKok_2023"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)

# ---- text preparation ---------------------------------------------------------

prep <- function(x) {
  x |>
    str_replace_all("(?<=\\d)\\s?-\\s?(?=\\d)", "–") |>
    str_replace_all("\\(\\s?[-–]\\s?(?=\\d)", "(–") |>
    str_replace_all("(?<=\\d)\\s?[-–]\\s?\\)\\s?", "–)") |>
    str_replace_all("(?<=[\\d)])\\s?[x×]\\s?(?=[\\d(]|c\\.)", " × ") |>
    str_replace_all("\\babout (?=\\d)", "c. ") |>
    # "Leaves: petiole ..." and "Male flowers: calyx ...": the label is the
    # sentence organ, the first piece is the organ after it
    str_replace_all(
      "(?<=^|\\. )(Leaves|Male flowers?|Female flowers?): ",
      "\\1; "
    ) |>
    flora_norm()
}

num <- "\\d+(?:\\.\\d+)?"
rng <- paste0(
  "(?:\\(",
  num,
  "–\\)\\s?)?(?:c\\.\\s?|(?:up )?to\\s)?",
  num,
  "(?:–",
  num,
  ")?(?:\\s?\\(–",
  num,
  "\\))?"
)
unit_re <- "(mm|cm|m)\\b"
cnt <- "(?:\\(\\d+–?\\)\\s?–?)?\\d+(?:–\\d+)?(?:\\s?\\(–\\d+\\))?"

grab <- function(x, keyword) {
  str_extract(x, paste0(rng, "\\s?", unit_re, "\\s?", keyword))
}
# a size chunk with no keyword ("7–25 mm"): the whole chunk is the size
bare_size <- function(x) {
  if (
    str_detect(
      x,
      paste0("^(c\\.\\s?|(up )?to\\s)?", rng, "\\s?", unit_re, "( long)?$")
    )
  ) {
    str_remove(x, " long$")
  } else {
    NA_character_
  }
}
grab_dims <- flora_grab_dims

hedged <- \(x) {
  str_detect(x, paste0(flora_hedge_re, "|more-or-less|more or less"))
}
qualifier <- \(x) str_match(x, flora_qual_re)[, 2]
hair_re <- paste0(
  "pubescen|tomentose|tomentum|tomentellous|hairy|hairs|hirsute|pilose|",
  "villous|villose|sericeous|velutinous|velvety|woolly|puberul|setose|",
  "strigose|scabrid|lanate|floccose|stellate|silky"
)
dry_re <- "\\bdr(y|ying|ied)\\b|puckered|crushed|crinkle|herbarium"
change_re <- paste0(
  "glabrescent|caducous|when young|initially|becoming|at first|early|young|",
  "maturing|with age|older|later|soon"
)
colour_words <- paste0(
  "white|whitish|cream|creamy|yellow|yellowish|green|greenish|pink|pinkish|",
  "red|reddish|orange|brown|brownish|purple|purplish|black|blackish|blue|",
  "bluish|grey|greyish"
)
colour_re <- paste0("\\b(", colour_words, ")\\b")
colour_only <- paste0(
  "^((pale|light|dark|bright|deep|dull|-|to|or|and|colou?red|-colou?red|",
  colour_words,
  ")[ -]?)+$"
)

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ           , ~re                                                    ,
  "bark"           , "^(outer |inner )?bark\\b"                             ,
  "twigs"          , "^(twigs?|shoots?)\\b"                                 ,
  "leaves"         , "^leaves|^leaf\\b|^stipules"                           ,
  "infructescence" , "^infructescences?\\b"                                 ,
  "inflorescences" , "^((male and female|male|female) )?inflorescences?\\b" ,
  "flowers"        , "^((male and female|male|female) )?flowers?\\b"        ,
  "fruit calyx"    , "^fruit(ing)? calyx"                                   ,
  "fruits"         , "^fruits?\\b"                                          ,
  "seeds"          , "^seeds?\\b"
)
piece_organs <- tribble(
  ~organ                 , ~re                                                       ,
  "bole"                 , "^bole\\b|^dbh\\b"                                        ,
  "inner bark"           , "^inner bark\\b"                                          ,
  "sapwood"              , "^sapwood\\b|^heartwood\\b|^wood\\b"                      ,
  "buds"                 , "^(resting |terminal )?buds?\\b"                          ,
  "hairs"                , "^hairs?\\b"                                              ,
  "petiole"              , "^petioles?\\b"                                           ,
  "lamina"               , "^lamina\\b"                                              ,
  "midrib"               , "^midribs?\\b"                                            ,
  "lateral veins"        , "^(lateral|main lateral|major) veins?\\b|^veins?\\b"      ,
  "intercostal venation" , "^(intercostal|tertiary|higher order)"                    ,
  "bracts"               , "^bract(s|eoles?)?\\b"                                    ,
  "calyx"                , "^(with )?calyx\\b"                                       ,
  "corolla"              , "^corolla\\b"                                             ,
  "stamens"              , "^stamens?\\b"                                            ,
  "filaments"            , "^(filaments?|anthers?)\\b"                               ,
  "pistil"               , "^(ovary|ovaries|styles?|stigmas?|pistillode|ovules?)\\b" ,
  "staminodes"           , "^staminodes?\\b"                                         ,
  "stalks"               , "^(fruit )?stalks?\\b|^peduncles?\\b|^pedicels?\\b"       ,
  "seeds"                , "^seeds?\\b"
)
# parts inside a piece, carried to the chunks after them
chunk_parts <- c(
  tube = "^(corolla |calyx )?tubes?\\b",
  lobes = "^(corolla |calyx )?lobes?\\b|^teeth\\b",
  apex = "^(apex|apices)\\b",
  base = "^(leaf )?bases?\\b",
  margin = "^margins?\\b",
  inner_bark = "^inner bark\\b",
  sapwood = "^sapwood\\b",
  buds = "^(resting |terminal )?buds?\\b",
  hairs = "^hairs\\b",
  bracts = "^bract(s|eoles?)?\\b",
  stalks = "^(fruit )?stalks?\\b|^peduncles?\\b|^pedicels?\\b",
  bole = "^bole\\b|^dbh\\b",
  glands = "\\bglands?\\b|glandular"
)
match_organ <- function(x, tab) {
  x <- str_to_lower(str_remove(x, "^(and|or|but|the) "))
  hit <- which(str_detect(x, tab$re))
  if (length(hit)) tab$organ[hit[1]] else NA_character_
}
match_part <- function(x) {
  x <- str_to_lower(x)
  hit <- which(str_detect(x, chunk_parts))
  if (length(hit)) names(chunk_parts)[hit[1]] else NA_character_
}

split_clauses <- function(text, first_par = TRUE) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- if (si == 1 && first_par) "habit" else match_organ(s, sent_organs)
    if (is.na(s_org)) {
      s_org <- str_to_lower(word(s, 1)) |> str_remove("[^a-z]+$")
    }
    sex <- str_match(
      str_to_lower(s),
      "^(male and female|male|female) (flowers?|inflorescences?)"
    )[, 2]
    pieces <- flora_split_pieces(s, ";")
    prev_org <- s_org
    piece_rows <- vector("list", length(pieces))
    for (pi in seq_along(pieces)) {
      p_org <- match_organ(pieces[pi], piece_organs)
      # "lobes ..." pieces continue the calyx or corolla before them
      if (is.na(p_org) && str_detect(str_to_lower(pieces[pi]), "^lobes?\\b")) {
        p_org <- prev_org
      }
      if (is.na(p_org)) {
        p_org <- s_org
      }
      # a leaf piece that is not petiole, midrib or veins is the blade
      # ("Leaves coriaceous, oblong, ..."; "...; membranous to coriaceous, ...")
      if (identical(p_org, "leaves")) {
        p_org <- "lamina"
      }
      prev_org <- p_org
      # the bare label piece of "Leaves: petiole ..." or "Male flowers: calyx"
      if (
        str_detect(
          pieces[pi],
          "^(Leaves|(Male|Female) flowers?|Infructescences?)$"
        )
      ) {
        next
      }
      chunks <- flora_split_pieces(pieces[pi], ",")
      part <- NA_character_
      cur_org <- p_org
      chunk_rows <- vector("list", length(chunks))
      part_own <- rep(FALSE, length(chunks))
      part_before <- NA_character_
      for (ci in seq_along(chunks)) {
        pt <- match_part(chunks[ci])
        # apex, base and margin name their own chunk only ("apex depressed,
        # smooth, glabrous": smooth and glabrous are the fruit's); the part
        # before them (tube, lobes) carries on after them
        # In a leaf blade piece an unlabelled alternative after "base" or
        # "apex" is still the base or apex ("base subcordate, rounded to
        # cuneate"; "base cuneate to attenuate, rarely rounded"; Lim_2010 rule)
        # until a gland, hair, glaucousness or size chunk.
        leaf_alt <- p_org == "lamina" &&
          is.na(pt) &&
          !str_detect(
            str_to_lower(chunks[ci]),
            paste0("\\d|gland|pit|glauc|glabr|bullate|", hair_re)
          )
        if (ci > 1 && part_own[ci - 1] && !leaf_alt) {
          part <- part_before
        } else if (ci > 1 && part_own[ci - 1] && leaf_alt) {
          part_own[ci] <- TRUE
        }
        if (
          identical(pt, "apex") ||
            identical(pt, "base") ||
            identical(pt, "margin")
        ) {
          part_before <- part
          part_own[ci] <- TRUE
        }
        # "without spines" after the twig hairs is the twig's
        if (str_detect(chunks[ci], "\\bspines?\\b") && p_org == "twigs") {
          cur_org <- "twigs"
        }
        # a bark piece names its inner bark and sapwood in later chunks
        if (identical(pt, "inner_bark")) {
          cur_org <- "inner bark"
        } else if (identical(pt, "sapwood")) {
          cur_org <- "sapwood"
        } else if (identical(pt, "buds") && p_org == "twigs") {
          cur_org <- "buds"
        } else if (identical(pt, "hairs") && p_org == "twigs") {
          cur_org <- "hairs"
        } else if (identical(pt, "bracts")) {
          cur_org <- "bracts"
        } else if (identical(pt, "stalks")) {
          cur_org <- "stalks"
        } else if (identical(pt, "bole")) {
          cur_org <- "bole"
        }
        if (!is.na(pt) && pt != "glands") {
          part <- pt
        }
        chunk_rows[[ci]] <- tibble(
          sentence = si,
          piece = pi,
          chunk = ci,
          sent_organ = s_org,
          sent_text = s,
          sex = sex,
          piece_organ = p_org,
          organ = cur_org,
          part = part,
          named = !is.na(pt) || ci == 1,
          piece_text = pieces[pi],
          text = chunks[ci]
        )
      }
      piece_rows[[pi]] <- bind_rows(chunk_rows)
    }
    bind_rows(piece_rows)
  })
}

# ---- row helpers ------------------------------------------------------------------

row <- flora_row
num_rows <- flora_value_rows
count_rows <- flora_count_rows
dim_rows <- function(
  traits2,
  raw_text,
  em = NA_character_,
  cq_text = raw_text
) {
  flora_dim_rows(traits2, raw_text, grab_dims, em, cq_text)
}
cat_rows <- function(trait, x, em = NA_character_) {
  flora_cat_rows(trait, flora_drop_asides(x), dict, em)
}

hairs_only <- paste0(
  "^((sparsely|densely|minutely|finely|shortly|thinly|very|rather|evenly|",
  "loosely|softly|faintly|slightly|appressed|adpressed|simple|persistently|",
  "short|long|dense|golden|silvery|brownish|brown|greyish|grey|whitish|",
  "yellowish|rusty|reddish|red-brown|pale|buff|tawny|rufous|fulvous|cream|",
  "covered with|spreading|bristly|erect|or|and|to|-)[ -]?)*",
  "(glabrous|",
  hair_re,
  ")[a-z]*$"
)
hair_core <- \(x) str_squish(str_remove(x, "\\s+with [a-z ,-]*\\bhairs?$"))
texture_only <- paste0(
  "^((membranaceous|membranous|chartaceous|coriaceous|thinly|thickly|thin|",
  "thick|stiffly|stiff)( to | or |[ -]|$))+$"
)
fruit_texture_re <- paste0(
  "ribbed|ridged|furrowed|grooved|pimpl|tubercul|warty|smooth|wrinkled|",
  "rugose|lenticellate"
)
leaf_shape_stop <- paste0(
  "\\d|shiny|dull|glossy|above|below|beneath|bullate|plane|between|glabr|",
  "hair|glauc|gland|drying|surface|vein|midrib|margin|coriaceous|chartaceous|",
  "membran"
)

# Leaf indumentum per surface in the lamina piece (Turner_2014 rule): hairy
# when a surface is hairy, glabrous when both are; nothing when a surface is
# glabrescent, the hairs are confined to the veins or base, or the chunk gives
# alternatives.
leaf_hairs <- function(piece) {
  ch <- str_remove(
    str_to_lower(flora_split_pieces(piece, ",")),
    "^(lamina|leaves) "
  )
  h <- ch[str_detect(ch, paste0("glabr|", hair_re))]
  if (!length(h) || hedged(piece)) {
    return(NULL)
  }
  if (
    any(str_detect(
      h,
      paste0(
        "(glabr)[a-z -]* (or|to) [a-z -]*(",
        hair_re,
        ")|",
        "(",
        hair_re,
        ")[a-z -]* (or|to) [a-z -]*(glabr)|except|midrib|vein|",
        "margin|petiole|base|young|mature|when|dry|glabrescent|",
        "^or |\\bbut\\b|usually|sometimes|rarely|often|occasionally"
      )
    ))
  ) {
    return(NULL)
  }
  glab_re <- paste0(
    "^glabrous( on both (sides|surfaces)| above and (beneath|below)| above ",
    "to beneath| on both sides| above| beneath| below)?$"
  )
  if (any(str_detect(h, hair_re) & !str_detect(h, "^glabrous\\b"))) {
    return(row("leaf_hairs_adult_leaves", "hairy", raw = piece))
  }
  if (
    all(str_detect(h, glab_re)) &&
      (any(str_detect(
        h,
        "^glabrous( on both (sides|surfaces)| above and (beneath|below)| above to beneath)?$"
      )) ||
        (any(str_detect(h, "above$")) &&
          any(str_detect(h, "(beneath|below)$"))))
  ) {
    return(row("leaf_hairs_adult_leaves", "glabrous", raw = piece))
  }
  NULL
}

# Merism of one sex: "4(–5)-merous" in the flower piece, else the calyx lobe
# number ("calyx 4-lobed", "lobes 3(–4)"; Ng_2002 question 2)
merous_rows <- function(x, em, calyx = FALSE) {
  lx <- str_to_lower(x)
  re <- if (calyx) {
    paste0(
      "(?:^calyx |^lobes |^calyx lobes )(",
      cnt,
      ")(?:-lobed)?(?!\\s?(×|mm|cm|–?\\s?\\d))"
    )
  } else {
    paste0("(", cnt, ")-merous")
  }
  if (calyx) {
    m <- str_match(lx, paste0("^(?:calyx )?(", cnt, ")-lobed"))
    if (is.na(m[1, 1])) {
      m <- str_match(lx, paste0("^(?:calyx )?lobes (", cnt, ")(?:,|$| [a-z])"))
    }
  } else {
    m <- str_match(lx, re)
  }
  if (is.na(m[1, 1])) {
    return(NULL)
  }
  note <- if (calyx) {
    "Calyx lobe number scored as merism (Ng_2002 question 2)."
  } else {
    NA_character_
  }
  count_rows("flower_perianth_merism", x, m[1, 2], em = em, notes = note)
}

score_chunk <- function(cl) {
  organ <- cl$organ
  x <- cl$text
  lx <- str_to_lower(x)
  so <- coalesce(cl$sent_organ, "")
  po <- coalesce(cl$piece_organ, "")
  part <- coalesce(cl$part, "")
  lp <- str_to_lower(cl$piece_text)
  if (is.na(organ) || hedged(lx) || str_detect(x, "\\b[A-Z]\\. [a-z]{4,}\\b")) {
    return(NULL)
  }
  dried <- str_detect(lx, dry_re)
  sex <- cl$sex
  sex_em <- \(what) if (is.na(sex)) what else paste(sex, what)
  acc <- flora_collector()
  add <- acc$add
  switch(
    organ,
    habit = if (cl$piece == 1) {
      pre <- str_remove(
        str_extract(lx, "^[^0-9]*"),
        "\\s*\\b(up to|to|c\\.)\\s*$"
      )
      if (
        cl$chunk == 1 ||
          str_detect(
            lx,
            "^(small |medium|big |large )?(trees?|shrubs?|treelets?)\\b"
          )
      ) {
        add(cat_rows("plant_growth_form", pre))
      }
      h <- grab(x, "(tall|high)\\b")
      if (!is.na(h)) add(num_rows("plant_height", h, cq_text = x))
    },
    bole = {
      d <- str_extract(x, paste0(rng, "\\s?", unit_re))
      if (
        str_detect(lx, "\\bdbh\\b") &&
          !is.na(d) &&
          cl$chunk == 1 + (part != "bole") * 0
      ) {
        add(num_rows("plant_diameter_breast_height", d, cq_text = x))
      }
    },
    bark = if (so == "bark" && !dried && part == "") {
      core <- str_remove(lx, "^(outer )?bark ")
      if (str_detect(core, colour_only)) {
        add(cat_rows("bark_colour", core))
      } else if (!str_detect(core, colour_re)) {
        add(cat_rows("bark_texture", core))
      }
    },
    twigs = if (so == "twigs" && !dried) {
      core <- hair_core(str_remove(lx, "^(twigs?|shoots?) "))
      if (str_detect(core, hairs_only) && !str_detect(lp, change_re)) {
        add(cat_rows("stem_hairs", core))
      }
      if (str_detect(core, "^without spines$")) {
        add(row(
          "plant_physical_defence_structures",
          "without spines",
          "absent",
          em = "twigs",
          notes = "DeKok_2023 question 3",
          raw = x
        ))
      }
    },
    buds = {
      if (!dried && part == "buds") {
        l <- grab(x, "long")
        if (!is.na(l)) {
          add(num_rows("bud_length", l, em = "leaf bud", cq_text = x))
        }
      }
    },
    petiole = if (so == "leaves") {
      l <- grab(x, "long")
      if (is.na(l)) {
        l <- bare_size(x)
      }
      if (!is.na(l)) add(num_rows("petiole_length", l, cq_text = x))
    },
    lamina = if (so == "leaves" && !dried) {
      core <- str_remove(lx, "^(lamina|leaves) ")
      if (part == "base") {
        if (!str_detect(lx, "gland|petiole|pit")) {
          add(cat_rows("leaf_base_shape", lx))
        }
      } else if (part == "apex") {
        add(cat_rows("leaf_apex_shape", lx))
      } else if (part == "margin") {
        if (!str_detect(lx, "gland")) add(cat_rows("leaf_margin", lx))
      } else if (part == "") {
        if (!is.null(grab_dims(x))) {
          add(dim_rows(c("leaf_length", "leaf_width"), x))
        } else if (str_detect(core, texture_only)) {
          add(cat_rows("leaf_constitution", core))
        } else if (
          str_detect(core, "\\bnot (sub)?glaucous( (below|beneath))?$")
        ) {
          add(row("leaf_glaucousness", "not glaucous", "not_glaucous", raw = x))
        } else if (str_detect(core, "^(sub)?glaucous( (below|beneath))?$")) {
          add(cat_rows("leaf_glaucousness", core))
        } else if (!str_detect(core, leaf_shape_stop)) {
          add(cat_rows("leaf_shape", core))
        }
      }
    },
    inflorescences = if (so == "inflorescences" && po == "inflorescences") {
      em <- sex_em("inflorescence")
      if (cl$piece == 1 && part == "") {
        l <- grab(x, "long")
        if (is.na(l)) {
          l <- bare_size(x)
        }
        if (
          !is.na(l) &&
            !str_detect(lx, "stalk|pedicel|peduncle|shoot|twig|branch")
        ) {
          add(num_rows("inflorescence_length", l, em = em, cq_text = x))
        }
        m <- str_match(
          lx,
          paste0(
            "^(?:with )?((?:c\\. |up to |to )?",
            cnt,
            ")(?:[- ]flowered| flowers?)$"
          )
        )
        if (!is.na(m[1, 1])) {
          add(count_rows(
            "flowers_per_inflorescence",
            x,
            str_replace(m[1, 2], "^up to ", "to "),
            em = em,
            unit = "{count}/{count}"
          ))
        } else if (
          str_detect(
            lx,
            "^(single|1)-flowered$|^(flowers? )?solitary$|^one flower$"
          )
        ) {
          add(row(
            "flowers_per_inflorescence",
            "1-flowered",
            "1",
            vt = "mean",
            unit = "{count}/{count}",
            em = em,
            raw = x
          ))
        }
        if (
          cl$chunk == 1 &&
            str_detect(lx, "\\baxillary\\b|\\bin (the )?leaf axils\\b") &&
            !str_detect(
              lx,
              "\\bor\\b|above|below|cauli|ramiflor|leafless|older|scars"
            )
        ) {
          add(row(
            "inflorescence_type",
            "axillary",
            "axillary",
            em = em,
            raw = x
          ))
        }
      }
    },
    flowers = if (so == "flowers" && po == "flowers") {
      em <- sex_em("flower")
      if (cl$chunk == 1 && cl$piece == 1) {
        add(merous_rows(x, em))
      }
      core <- str_remove(lx, "^((male|female) )?flowers? ")
      core <- str_remove(core, "^corolla ")
      if (str_detect(core, colour_only) && !str_detect(lp, "in bud")) {
        add(cat_rows("flower_colour", core, em = em))
      }
      if (
        str_detect(
          core,
          "^((unpleasantly|strongly|sweetly|faintly) )?(fragrant|scented)$"
        )
      ) {
        add(cat_rows("flower_scent_production", core, em = em))
      }
    },
    calyx = if (so == "flowers") {
      em <- sex_em("flower")
      add(merous_rows(x, em, calyx = TRUE))
      if (part == "lobes" && !is.null(grab_dims(x))) {
        add(dim_rows(
          c("flower_sepal_length", NA),
          x,
          em = sex_em("flower calyx lobe")
        ))
      } else if (
        part == "lobes" && !is.na(grab(x, "long")) && !str_detect(lx, "tube")
      ) {
        add(num_rows(
          "flower_sepal_length",
          grab(x, "long"),
          em = sex_em("flower calyx lobe"),
          cq_text = x
        ))
      }
    },
    corolla = if (so == "flowers" && !str_detect(lp, "in bud|unknown")) {
      em <- sex_em("flower")
      core <- str_remove(lx, "^corolla ")
      if (part == "") {
        add(cat_rows("flower_shape", core, em = em))
        if (str_detect(core, colour_only)) {
          add(cat_rows("flower_colour", core, em = em))
        }
        if (!is.null(grab_dims(x))) {
          add(dim_rows(
            c("flower_length", NA),
            x,
            em = sex_em("flower corolla")
          ))
        } else {
          l <- grab(x, "long")
          if (is.na(l)) {
            l <- bare_size(core)
          }
          if (!is.na(l)) {
            add(num_rows(
              "flower_length",
              l,
              em = sex_em("flower corolla"),
              cq_text = x
            ))
          }
        }
      } else if (part == "tube") {
        l <- grab(x, "long")
        if (is.na(l)) {
          l <- bare_size(str_remove(lx, "^(corolla )?tubes?,? "))
        }
        if (!is.na(l) && is.null(grab_dims(x))) {
          add(num_rows(
            "flower_length",
            l,
            em = sex_em("flower corolla tube"),
            cq_text = x
          ))
        }
      } else if (part == "lobes") {
        if (!is.null(grab_dims(x))) {
          add(
            dim_rows(
              c("flower_petal_length", NA),
              x,
              em = sex_em("flower corolla lobe")
            ) |>
              mutate(notes = paste(notes, "DeKok_2023 question 4"))
          )
        }
      }
    },
    stamens = if (so == "flowers" && cl$chunk == 1) {
      m <- str_match(lx, paste0("^stamens ((?:c\\. )?", cnt, ")$"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_fertile_stamens_count",
          x,
          m[1, 2],
          em = sex_em("flower")
        ))
      }
    },
    fruits = if (
      so == "fruits" &&
        !dried &&
        !str_detect(lp, "\\(immature\\)|in clusters? of|^fruits in")
    ) {
      sx <- str_remove(lx, "^fruits? ")
      if (
        part == "" &&
          !str_detect(
            sx,
            paste0(
              "\\d|",
              hair_re,
              "|glabr|smooth|apex|^(solitary|subsessile|large|minute|single)$|",
              colour_re,
              "|symmetric|woody|fleshy"
            )
          )
      ) {
        add(cat_rows("fruit_shape", sx))
      }
      if (part == "") {
        if (!is.null(grab_dims(x))) {
          add(dim_rows(c("fruit_length", "fruit_width"), x))
        } else {
          l <- grab(x, "long")
          if (!is.na(l)) {
            add(num_rows("fruit_length", l, cq_text = x))
          }
          w <- grab(x, "wide")
          if (!is.na(w)) {
            add(num_rows("fruit_width", str_remove(w, "\\s?wide"), cq_text = x))
          }
          d <- grab(x, "(diam(eter|\\.)?|across)")
          if (!is.na(d)) {
            add(num_rows(
              "fruit_width",
              str_remove(d, "\\s?(diam.*|across)$"),
              notes = "Fruit diameter scored as fruit_width.",
              cq_text = x
            ))
          }
        }
        if (
          str_detect(hair_core(sx), hairs_only) && !str_detect(lp, change_re)
        ) {
          add(cat_rows("fruit_surface_hairs", hair_core(sx)))
        }
        if (str_detect(sx, fruit_texture_re) && !str_detect(sx, hair_re)) {
          add(cat_rows("fruit_surface_texture", sx))
        }
        # ripe colour: "red when mature", "ripening yellow", "green ripening red"
        col <- if (str_detect(sx, "ripening|turning")) {
          str_remove(sx, "^.*\\b(ripening|turning)\\b( soft and)?\\s*")
        } else {
          str_remove(sx, "\\s*when (mature|ripe)$")
        }
        if (
          str_detect(col, colour_only) &&
            !str_detect(sx, "young|immature|unripe|dry|drying")
        ) {
          add(cat_rows("fruit_colour", col))
        }
      }
    },
    seeds = if (so == "seeds" && cl$chunk == 1 && !str_detect(lp, "unknown")) {
      m <- str_match(
        lx,
        paste0("^seeds? ((?:usually )?(?:(?:up )?to |c\\. )?", cnt, ")$")
      )
      if (!is.na(m[1, 1])) {
        v <- str_remove(str_replace(m[1, 2], "^up to ", "to "), "^usually ")
        add(count_rows("seeds_per_fruit", x, v, unit = "{count}/{count}"))
      }
    }
  )
  out <- bind_rows(acc$rows())
  if (!nrow(out)) {
    return(NULL)
  }
  out |> mutate(trait_value_raw = coalesce(trait_value_raw, x))
}

character_of <- function(x) {
  lx <- str_to_lower(flora_strip_specimens(x))
  case_when(
    str_detect(lx, paste0(num, "\\s?", unit_re)) ~ "size",
    str_detect(lx, paste0("glabr|", hair_re)) ~ "indumentum",
    str_detect(lx, "accrescent") ~ "size",
    str_detect(
      lx,
      "coriaceous|chartaceous|membran|woody|fleshy|corky|brittle|leafy"
    ) ~ "texture",
    str_detect(lx, "vein|venation|reticulat|scalariform|brochido") ~ "venation",
    str_detect(lx, "gland") ~ "glands",
    str_detect(lx, "spine") ~ "armature",
    str_detect(lx, "\\d|solitary|clusters|pairs|rows") ~ "count",
    str_detect(lx, paste0("\\b(", colour_words, ")")) ~ "colour",
    str_detect(lx, "valvate|imbricate|overlapping|in two whorls|inserted") ~
      "arrangement",
    str_detect(lx, "free|joined|connate|fused") ~ "fusion",
    TRUE ~ "description"
  )
}

rare_q <- c("sometimes", "rarely", "occasionally", "very rarely", "less often")

unmapped_organ <- function(organ, part, sent_organ, sent_text, sex) {
  sx <- if_else(is.na(sex), "", paste0(sex, " "))
  case_when(
    sent_organ == "leaves" &
      organ %in%
        c("lamina", "midrib", "lateral veins", "intercostal venation") ~
      case_when(
        organ == "lamina" & part %in% c("base", "apex", "margin") ~ paste(
          "leaf",
          part
        ),
        organ == "lamina" ~ "leaf blade",
        TRUE ~ paste("leaf", organ)
      ),
    sent_organ == "leaves" & organ == "petiole" ~ "petiole",
    organ %in% c("calyx", "corolla") & sent_organ == "flowers" ~ paste0(
      sx,
      "flower ",
      organ,
      if_else(part %in% c("tube", "lobes"), paste0(" ", part), "")
    ),
    organ %in% c("stamens", "filaments", "pistil", "staminodes") ~ paste0(
      sx,
      "flower ",
      organ
    ),
    organ == "bracts" ~ paste0(sx, "inflorescence bracts"),
    organ %in% c("inflorescences", "flowers") ~ paste0(sx, organ),
    organ == "calyx" & sent_organ == "fruits" ~ "fruit calyx",
    organ == "stalks" & sent_organ == "fruits" ~ "fruit stalk",
    organ == "stalks" ~ paste0(sx, "inflorescence stalk"),
    organ == "buds" ~ "resting bud",
    organ == "hairs" ~ "twig hairs",
    organ == "bole" ~ "bole",
    organ == "habit" & part == "bole" ~ "bole",
    TRUE ~ organ
  )
}

parse_description <- function(p, score = TRUE) {
  text <- prep(p$text)
  cl <- split_clauses(text, p$first_par)
  if (!nrow(cl)) {
    return(NULL)
  }
  cl$id <- seq_len(nrow(cl))
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    if (!score) {
      return(NULL)
    }
    r <- score_chunk(as.list(cl[i, ]))
    # an inherited-organ chunk gives a number only when it starts with one
    if (
      !is.null(r) &&
        !cl$named[i] &&
        !str_detect(
          str_to_lower(cl$text[i]),
          paste0(
            "^((",
            paste(rare_q, collapse = "|"),
            ") )?((up )?to )?(c\\. ?)?[\\d(]"
          )
        )
    ) {
      r <- r |> filter(unit %notin% c("mm", "cm", "m"))
    }
    r
  })
  cl$hair_done <- FALSE
  if (score) {
    for (i in cl$id[
      cl$sent_organ %in% "leaves" & cl$piece_organ %in% "lamina" & cl$chunk == 1
    ]) {
      h <- leaf_hairs(cl$piece_text[i])
      if (!is.null(h)) {
        cl$rows[[i]] <- bind_rows(cl$rows[[i]], h)
        ids <- cl$id[
          cl$sentence == cl$sentence[i] &
            cl$piece == cl$piece[i] &
            str_detect(str_to_lower(cl$text), paste0("glabr|", hair_re))
        ]
        cl$hair_done[ids] <- TRUE
      }
    }
  }
  pos <- rep(NA_integer_, nrow(cl))
  from <- 1L
  for (i in seq_len(nrow(cl))) {
    k <- str_locate(str_sub(text, from), fixed(str_sub(cl$text[i], 1, 25)))[
      1,
      1
    ]
    if (!is.na(k)) {
      pos[i] <- from + k - 1L
      from <- pos[i]
    }
  }
  pos <- round(coalesce(pos, 1L) * nchar(p$text) / max(nchar(text), 1))
  pages <- map(pos, \(k) flora_page_at(p, k))
  cl$pdf_page <- map_int(pages, \(x) as.integer(x[["pdf"]]))
  cl$printed_page <- map_int(pages, \(x) as.integer(x[["printed"]]))
  scored <- map_lgl(cl$rows, \(r) !is.null(r) && nrow(r) > 0)
  if (!any(scored)) {
    cl$rows[[1]] <- row("none", NA, raw = NA_character_)
  }
  mapped <- cl |>
    filter(scored | !any(scored) & id == 1) |>
    select(id, sentence, piece, pdf_page, printed_page, rows, piece_text) |>
    unnest(rows) |>
    filter(trait != "none") |>
    group_by(sentence, piece, trait, entity_measured) |>
    mutate(
      cq = if_else(
        (value_type == "mode" |
          coalesce(unit, "") %in% c("{count}/{count}", "{count}") |
          trait == "plant_height") &
          is.na(cq) &
          any(cq %in% rare_q),
        "usually",
        cq
      )
    ) |>
    ungroup()
  # "4-merous" wins over the calyx lobe number of the same flower sentence
  mapped <- mapped |>
    group_by(sentence, trait) |>
    filter(
      !(trait == "flower_perianth_merism" &
        str_detect(coalesce(notes, ""), "^Calyx lobe number") &
        any(!str_detect(coalesce(notes, ""), "^Calyx lobe number")))
    ) |>
    ungroup()
  # only the first size of a trait in a piece is scored, unless it is a rarer
  # alternative ("Tree to 20 m, rarely to 30 m tall")
  dup_size <- mapped |>
    filter(unit %in% c("mm", "cm", "m"), cq %notin% rare_q) |>
    arrange(id) |>
    group_by(sentence, piece, trait, entity_measured) |>
    filter(id != first(id)) |>
    pull(id)
  mapped <- mapped |>
    filter(!(id %in% dup_size & unit %in% c("mm", "cm", "m"))) |>
    select(-sentence, -piece)
  scored[cl$id %notin% mapped$id] <- FALSE
  unmapped <- cl |>
    filter(!scored, !hair_done) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      piece_text,
      notes = flora_unmapped_note(
        unmapped_organ(organ, coalesce(part, ""), sent_organ, sent_text, sex),
        if_else(
          str_detect(str_to_lower(text), "unknown"),
          "presence",
          character_of(text)
        ),
        case_when(
          hedged(text) ~ "hedged",
          str_detect(text, "\\b[A-Z]\\. [a-z]{4,}\\b") ~ "names another taxon",
          str_detect(str_to_lower(text), dry_re) ~
            "colour or surface on drying (herbarium)",
          str_detect(str_to_lower(text), "unknown") ~ "organ not known",
          organ == "calyx" & sent_organ == "fruits" ~
            "accrescent fruit calyx; candidate trait",
          sent_organ == "fruit calyx" ~
            "accrescent fruit calyx; candidate trait",
          organ == "stalks" & sent_organ == "fruits" ~
            "candidate fruit_pedicel_length",
          organ == "staminodes" ~ "candidate staminode count",
          organ == "lateral veins" & str_detect(text, "\\d") ~
            "lateral vein number; candidate trait",
          organ == "lateral veins" & str_detect(text, "brochido") ~
            "brochidodromous venation; candidate trait",
          organ == "stamens" & str_detect(text, "pairs") ~
            "stamens counted in pairs",
          TRUE ~ ""
        )
      ),
      pdf_page,
      printed_page
    )
  bind_rows(mapped |> select(-id), unmapped) |>
    mutate(block = p$block, rank = p$rank, source_section = "Description")
}

# ---- descriptions ------------------------------------------------------------------

desc_paras <- paras |>
  filter(
    section == "Description",
    rank %in% c("family", "genus", "species", "variety")
  ) |>
  group_by(block) |>
  mutate(first_par = row_number() == 1) |>
  ungroup() |>
  mutate(text = flora_apply_fixes(text, fixes, printed_page))

own_sp <- map_dfr(which(desc_paras$rank %in% c("species", "variety")), \(i) {
  parse_description(desc_paras[i, ])
})

# Family (p. 7) and genus (pp. 8--9) descriptions: the unqualified statements
# are scored by hand from their own clauses; every other clause stays
# unmapped. Family values apply to Diospyros, the only genus in Peninsular
# Malaysia; the most specific rank wins in the copy-down.
higher_un <- map_dfr(which(desc_paras$rank %in% c("family", "genus")), \(i) {
  parse_description(desc_paras[i, ], score = FALSE)
})
h <- function(
  trait,
  clause,
  level,
  rank,
  page,
  cq = NA_character_,
  em = NA_character_,
  raw = clause,
  notes = NA_character_
) {
  row(trait, clause, level, cq = cq, em = em, raw = raw, notes = notes) |>
    mutate(
      block = if (rank == "family") "Ebenaceae" else "Diospyros",
      rank = rank,
      source_section = "Description",
      pdf_page = page + 1L,
      printed_page = page
    )
}
higher_rows <- bind_rows(
  h(
    "plant_growth_form",
    "trees shrubs",
    "tree shrub",
    "family",
    7L,
    raw = "Trees or shrubs"
  ),
  h(
    "sex_type",
    "dioecious polygamous",
    "dioecious polygamous",
    "family",
    7L,
    raw = "dioecious, or polygamous"
  ),
  h(
    "leaf_stipule_presence",
    "stipules absent",
    "stipule_absent",
    "family",
    7L,
    raw = "Stipules absent"
  ),
  h(
    "leaf_phyllotaxis",
    "alternate",
    "alternate",
    "family",
    7L,
    raw = "Leaves alternate"
  ),
  h("leaf_margin", "entire", "entire", "family", 7L, raw = "margin entire"),
  h(
    "flower_perianth_symmetry",
    "actinomorphic",
    "actinomorphic_general",
    "family",
    7L
  ),
  h(
    "fruit_type",
    "berry",
    "berry",
    "family",
    7L,
    raw = "a few- to several-seeded berry"
  ),
  h(
    "plant_growth_form",
    "trees shrubs",
    "tree shrub",
    "genus",
    8L,
    raw = "Trees or shrubs"
  ),
  h(
    "sex_type",
    "dioecious",
    "dioecious",
    "genus",
    8L,
    cq = "usually",
    raw = "dioecious (rarely bisexual, very rarely monoecious)"
  ),
  h(
    "sex_type",
    "bisexual",
    "hermaphrodite",
    "genus",
    8L,
    cq = "rarely",
    raw = "dioecious (rarely bisexual, very rarely monoecious)",
    notes = "Bisexual plants scored as hermaphrodite (DeKok_2023 question 5)."
  ),
  h(
    "sex_type",
    "monoecious",
    "monoecious",
    "genus",
    8L,
    cq = "very rarely",
    raw = "dioecious (rarely bisexual, very rarely monoecious)"
  ),
  h(
    "leaf_compoundness",
    "simple",
    "simple",
    "genus",
    8L,
    raw = "Leaves simple"
  ),
  h("leaf_phyllotaxis", "alternate", "alternate", "genus", 8L),
  h("leaf_petiole_presence", "petiolate", "petiole_present", "genus", 8L),
  h("leaf_margin", "entire", "entire", "genus", 8L, raw = "margin entire"),
  h(
    "inflorescence_type",
    "cymose",
    "cyme",
    "genus",
    8L,
    raw = "Inflorescences cymose (with basic cymose unit of 3, 5 or 7 flowers, sometimes reduced to one flower, sometimes branching to carry multiple units)"
  ),
  h(
    "flower_structural_sex_type",
    "unisexual",
    "unisexual",
    "genus",
    8L,
    cq = "usually",
    raw = "Flowers unisexual (sporadically bisexual)"
  ),
  h(
    "flower_structural_sex_type",
    "bisexual",
    "bisexual",
    "genus",
    8L,
    cq = "sporadically",
    raw = "Flowers unisexual (sporadically bisexual)"
  ),
  h(
    "flower_perianth_symmetry",
    "radially symmetrical",
    "actinomorphic_general",
    "genus",
    8L
  ),
  h(
    "flower_anther_attachment",
    "basifixed",
    "basifixed",
    "genus",
    9L,
    em = "male flower",
    raw = "anthers basifixed"
  ),
  h(
    "flower_anther_dehiscence",
    "longitudinal slits",
    "longitudinal_slit",
    "genus",
    9L,
    em = "male flower",
    raw = "dehiscing by longitudinal slits"
  ),
  h(
    "flower_ovary_position",
    "superior",
    "superior",
    "genus",
    9L,
    em = "female flower",
    raw = "ovary superior"
  ),
  h("fruit_type", "berry", "berry", "genus", 9L, raw = "Fruit a berry")
) |>
  mutate(
    # numbers are never copied down; kept at genus rank
    pdf_page = as.integer(pdf_page)
  )
genus_counts <- bind_rows(
  count_rows("flower_perianth_merism", "3–5(–8)-merous", "3–5(–8)"),
  count_rows("seeds_per_fruit", "Seeds 1–16", "1–16", unit = "{count}/{count}"),
  count_rows(
    "flower_structural_carpels_count",
    "2–8-carpellate",
    "2–8",
    em = "female flower"
  )
) |>
  mutate(
    block = "Diospyros",
    rank = "genus",
    source_section = "Description",
    pdf_page = if_else(trait == "flower_perianth_merism", 9L, 10L),
    printed_page = pdf_page - 1L
  )
# higher-rank clauses now scored are dropped from the unmapped rows
scored_re <- paste0(
  "^(Trees or shrubs|dioecious|or polygamous|Stipules absent|Leaves alternate|",
  "margin entire|actinomorphic|a few- to several-seeded berry|",
  "Leaves simple|alternate|petiolate|Inflorescences cymose|",
  "Flowers unisexual \\(sporadically bisexual\\)|radially symmetrical|",
  "3–5\\(–8\\)-merous|anthers basifixed|dehiscing by longitudinal slits|",
  "Female flowers: ovary superior|ovary superior|Fruit a berry|Seeds 1–16|",
  "2–8-carpellate)"
)
higher_un <- higher_un |>
  filter(!str_detect(trait_value_raw, scored_re))
own <- bind_rows(own_sp, higher_rows, genus_counts, higher_un)

# ---- later sections ----------------------------------------------------------------

later <- paras |>
  filter(
    section %notin% c("Description", "Nomenclature"),
    rank %in% c("family", "genus", "species", "variety")
  ) |>
  mutate(sentence = map(text, \(t) flora_split_sentences(t))) |>
  select(block, rank, section, pdf_page, printed_page, sentence) |>
  unnest(sentence) |>
  mutate(sentence = str_squish(sentence)) |>
  filter(sentence != "")

later_unmapped <- later |>
  transmute(
    block,
    rank,
    trait = NA_character_,
    trait_value_raw = sentence,
    notes = flora_unmapped_note("section", "text", str_to_lower(section)),
    source_section = section,
    pdf_page,
    printed_page
  )

# Flowering and fruiting months from "Collected in flower from March to July
# and fruit from July to April" (months of the collections, as printed;
# Kiew_2015 precedent). "Fruiting all year round" is every month.
months <- c(
  "January",
  "February",
  "March",
  "April",
  "May",
  "June",
  "July",
  "August",
  "September",
  "October",
  "November",
  "December"
)
month_re <- paste(months, collapse = "|")
calendar <- function(x) {
  if (str_detect(x, "all (the )?year( round)?|throughout the year")) {
    return(strrep("y", 12))
  }
  x <- str_replace_all(x, "between (\\w+) and", "between \\1 to")
  tok <- str_extract_all(x, paste0(month_re, "|–|\\bto\\b"))[[1]]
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
      joining <- TRUE
    }
  }
  if (!any(on)) NA_character_ else paste(if_else(on, "y", "n"), collapse = "")
}
pheno <- later |>
  filter(
    section == "Ecology",
    rank %in% c("species", "variety"),
    str_detect(sentence, "^Collected in (flower|fruit)|^Fruiting all year")
  ) |>
  mutate(
    flower = str_extract(sentence, "\\bflower\\b(?:(?! fruit)[^;.])*"),
    fruit = str_extract(sentence, "\\bfruit(ing)?\\b[^;.]*"),
    # "Collected in flower and fruit in May" names both
    flower = if_else(
      str_detect(sentence, "in flower and (in )?fruit"),
      fruit,
      flower
    )
  ) |>
  pivot_longer(c(flower, fruit), names_to = "what", values_to = "part") |>
  filter(!is.na(part)) |>
  mutate(value = map_chr(part, calendar)) |>
  filter(!is.na(value))
pheno_rows <- pheno |>
  transmute(
    block,
    rank,
    trait = if_else(what == "flower", "flowering_time", "fruiting_time"),
    trait_value_raw = sentence,
    trait_value = str_squish(part),
    trait_value_clean = value,
    value_type = "mode",
    unit = NA_character_,
    cq = NA_character_,
    entity_measured = NA_character_,
    notes = if_else(
      str_detect(sentence, "all year"),
      "'all year round' scored as every month.",
      "Months of the flowering or fruiting collections, as printed."
    ),
    source_section = "Ecology",
    pdf_page,
    printed_page
  )

# ---- higher ranks, inheritance, assembly ------------------------------------------

taxa <- paras |>
  filter(rank %in% c("species", "variety")) |>
  distinct(block, rank, status) |>
  mutate(
    genus = word(block, 1),
    species = word(block, 1, 2),
    has_description = block %in% desc_paras$block
  )
members <- taxa |>
  filter(has_description | rank != "species") |>
  transmute(block, genus, group = NA_character_, species, rank)

higher_scored <- bind_rows(higher_rows, genus_counts)
# family values count for the genus members too (one local genus)
copied <- flora_copy_down(
  higher_rows = higher_scored |>
    mutate(block = if_else(block == "Ebenaceae", "Diospyros", block)) |>
    group_by(trait, entity_measured) |>
    filter(rank == "genus" | !any(rank == "genus")) |>
    ungroup(),
  own_rows = own |> filter(rank %in% c("species", "variety")),
  members = members
)
rejected <- attr(copied, "rejected")
# "Male flowers unknown", "Female flowers unknown", "Fruits unknown" and
# "Seeds unknown" block the copied and inherited values of that organ
unknown <- own |>
  filter(
    rank %in% c("species", "variety"),
    is.na(trait),
    str_detect(trait_value_raw, "(?i)\\bunknown\\b")
  ) |>
  transmute(
    block,
    what = str_to_lower(str_extract(
      trait_value_raw,
      "(?i)^(male flowers?|female flowers?|male inflorescences?|female inflorescences?|fruits?|seeds?|corolla|flowers?)"
    ))
  ) |>
  filter(!is.na(what))
blocked <- function(d) {
  d |>
    left_join(unknown, by = "block", relationship = "many-to-many") |>
    filter(
      is.na(what) |
        !(str_detect(what, "^male flower") &
          str_detect(coalesce(entity_measured, ""), "^male flower") |
          str_detect(what, "^female flower") &
            str_detect(coalesce(entity_measured, ""), "^female flower") |
          str_detect(what, "^fruit") & str_detect(trait, "^fruit") |
          str_detect(what, "^seed") & str_detect(trait, "^seed"))
    ) |>
    select(-what) |>
    distinct()
}
copied <- blocked(copied)

inherited <- flora_inherit_infraspecific(
  own_rows = bind_rows(
    own,
    copied |> left_join(taxa |> select(block, rank), by = "block")
  ) |>
    filter(rank %in% c("species", "variety")),
  members = members
) |>
  select(-rank) |>
  blocked()

out <- bind_rows(
  own |> mutate(rank_scored_from = NA_character_),
  copied,
  inherited,
  later_unmapped |> mutate(rank_scored_from = NA_character_),
  pheno_rows |> mutate(rank_scored_from = NA_character_)
) |>
  select(-any_of(c("piece_text", "rank"))) |>
  left_join(
    bind_rows(
      taxa |> select(block, taxon_rank = rank),
      tibble(
        block = c("Ebenaceae", "Diospyros"),
        taxon_rank = c("family", "genus")
      )
    ),
    by = "block"
  ) |>
  transmute(
    taxon_name = block,
    taxon_rank,
    rank_scored_from,
    commonness_qualifier = cq,
    # an FPM species description describes the taxon in Peninsular Malaysia
    population_region = if_else(
      taxon_rank %in% c("species", "variety") & !is.na(trait),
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
    notes,
    source_id = NA_character_
  )

out <- out |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  arrange(
    match(taxon_rank, c("family", "genus", "species", "variety")),
    taxon_name,
    pdf_page
  ) |>
  flora_finalise(traits)

write_csv(out, file.path(raw_dir, "trait_data.csv"), na = "")
write_csv(
  flora_unmapped_summary(out),
  file.path(raw_dir, "unmapped_terms.csv"),
  na = ""
)

n_mapped <- out |>
  filter(!is.na(trait), trait != "") |>
  count(taxon_name, name = "n_mapped_rows")
flags <- taxa |>
  left_join(n_mapped, by = c("block" = "taxon_name")) |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status,
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag = case_when(
      block %in%
        c(
          "Diospyros ferrea",
          "Diospyros lanceifolia"
        ) ~ "One variety in Peninsular Malaysia: the description is under that variety (variety rank).",
      block ==
        "Diospyros undulata" ~ "Only var. cratericalyx occurs in Peninsular Malaysia; the description is printed under the species and scored at species rank.",
      block ==
        "Diospyros undulata var. cratericalyx" ~ "Single local variety with no description of its own; species values inherited.",
      rank ==
        "variety" ~ "Variety with its own description; silent traits inherited from the species.",
      block %in% unknown$block ~ paste0(
        "Some organs unknown (",
        map_chr(block, \(b) {
          paste(unique(unknown$what[unknown$block == b]), collapse = ", ")
        }),
        "): no values for them copied down or inherited."
      ),
      TRUE ~ ""
    )
  ) |>
  bind_rows(
    tibble(
      taxon_name = c(
        excluded$taxon_name,
        "Diospyros coriacea",
        "Diospyros blancoi",
        "Diospyros ebenum",
        "Diospyros kaki",
        "Diospyros discolor"
      ),
      taxon_rank = c(rep("species", nrow(excluded)), rep("species", 5)),
      status = c(
        if_else(
          excluded$taxon_name == "Diospyros hirsuta",
          "dubious",
          "excluded"
        ),
        "key only",
        rep("not treated", 4)
      ),
      n_mapped_rows = 0L,
      flag = c(
        if_else(
          excluded$taxon_name == "Diospyros hirsuta",
          "Dubious taxa (p. 116): var. malacca, type unknown; not scored.",
          "Excluded Names (p. 116): not Ebenaceae or doubtful; not scored."
        ),
        "In the keys to species only (pp. 10--20): known from Singapore and Borneo, not Peninsular Malaysia; not scored.",
        "Introduced species named in the genus Distribution (p. 9) and Plate 4; no description or habit printed; not scored.",
        "Introduced species named in the genus Distribution (p. 9); no description or habit printed; not scored.",
        "Introduced species named in the genus Distribution (p. 9); no description or habit printed; not scored.",
        "Cultivated species named in the genus Reproductive biology (p. 10), in a passage paraphrased from Ng (2002) TFSS; not scored (regional counterpart)."
      )
    )
  )
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
