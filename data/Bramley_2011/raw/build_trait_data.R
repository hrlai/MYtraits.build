# Bramley_2011: extract traits from the Tree Flora of Sabah and Sarawak
# Lamiaceae s.l. treatment (G.L.C. Bramley et al. 2011, TFSS vol. 7: 1--86).
# Input is the PDF text layer (born-digital), segmented in
# raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Bramley_2011/raw/trait_data.csv      mapped and unmapped records
#   data/Bramley_2011/raw/unmapped_terms.csv  summary of unmapped records
#   data/Bramley_2011/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Middleton_2004: each description is split into sentences
# (one organ each), ";" pieces and "," chunks. A chunk takes the organ it
# starts with, else the organ of its piece or sentence. Scorers run per organ;
# every chunk that scores nothing stays as an unmapped row. Later sections are
# kept one sentence per row. Names are as printed.
#
# Lamiaceae specifics (question numbers are those of metadata.yml):
# - Teijsmanniodendron and Vitex have compound (also unifoliolate) leaves: the
#   blade is the leaflet (entity_measured = leaflet; central and lateral
#   leaflets apart where the source gives both).
# - Two-lipped corollas: the lobes of each lip are corolla lobe rows, told
#   apart by entity_measured (question 2).
# - The fruit is described with its persistent calyx: "calyx ..." pieces of the
#   fruit sentence are not the fruit and stay unmapped.
# - Pyrenes are one-seeded, so their number is seeds_per_fruit (question 3).
# - Ovary locules are half carpels here and are not scored (question 4).
suppressPackageStartupMessages(library(tidyverse))
source("data/Bramley_2011/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Bramley_2011/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
plain_colours <- c(
  "(?<![a-z])whitish\\b|(?<![a-z])white\\b|\\bcream" = "white",
  "(?<![a-z])(grey|greyish)\\b" = "grey",
  "\\bfawn\\b|(?<![a-z])brown(ish)?\\b" = "brown",
  "(?<![a-z])yellow(ish)?\\b" = "yellow",
  "(?<![a-z])green(ish)?\\b" = "green",
  "(?<![a-z])blue\\b|(?<![a-z])bluish\\b" = "blue",
  "(?<![a-z])(purple|purplish|violet)\\b" = "purple",
  "(?<![a-z])pink\\b" = "pink",
  "(?<![a-z])(red|reddish)\\b" = "red",
  "(?<![a-z])black\\b" = "black"
)
# terms of this treatment not in the shared dictionary, ahead of its rows
local_terms <- list(
  leaf_discolority = c(
    "not distinctly (different in colour|discolorous)" = "concolorous",
    "distinctly different in colour" = "discolorous"
  ),
  leaf_lobation = c("\\bunlobed\\b" = "unlobed"),
  leaf_margin = c("\\bteeth\\b" = ""),
  stem_shape = c(
    "(round|terete) to (obtusely quadrangular|tetragonal) in cross-section" = "terete angular",
    "subquadrangular to round in cross-section" = "terete angular"
  ),
  inflorescence_type = c(
    "panicles of [a-z -]*cymes" = "panicle",
    "appearance of|fallen cymes" = "",
    "\\bheads\\b" = "head",
    "\\bsingle flower" = "solitary"
  ),
  flower_shape = c(
    "funnel- or salver-shaped" = "funnelform salverform",
    "(weakly|slightly|obscurely|less|occasionally) 2-lipped" = "",
    "2-lipped" = "bilabiate"
  ),
  flower_perianth_symmetry = c(
    "radially or weakly bilaterally symmetrical" = "actinomorphic_general zygomorphic"
  ),
  flower_scent_production = c(
    "sweet smell|\\baromatic\\b" = "scent_produced"
  ),
  flower_anther_dehiscence = c(
    "pore-like opening at the apex [a-z ]*\\bsplit" = "poricidal longitudinal_slit"
  ),
  leaf_intramarginal_vein = c(
    "\\b(imperfect|incomplete) [a-z ]*veins?" = "",
    "veins? absent" = "intramarginal_vein_absent",
    "intramarginal vein" = "intramarginal_vein_present"
  ),
  flower_anther_colour = plain_colours,
  flower_style_colour = plain_colours,
  inflorescence_colour = plain_colours
)
for (t in names(local_terms)) {
  dict[[t]] <- c(local_terms[[t]], dict[[t]])
}

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)

# ---- text preparation ---------------------------------------------------------

prep <- function(x) {
  x |>
    # "Leaves: blades ..." heads the pieces of the sentence
    str_replace_all("\\b(Leaves|Flowers|Fruits): ", "\\1; ") |>
    # "8–13 cm (that of lateral leaflets 5–15 × 2–5 cm)"
    str_replace_all(
      " \\((that )?of lateral leaflets ([^()]*(?:\\([^()]*\\)[^()]*)*)\\)",
      ", that of lateral leaflets \\2"
    ) |>
    str_replace_all("(\\d) (\\(mostly [^()]*\\)) cm long", "\\1 cm long \\2") |>
    # "green turning white, then black": the last colour is the ripe one
    str_replace_all(", (then|later|maturing) ", " \\1 ") |>
    flora_norm()
}

num <- "\\d+(?:\\.\\d+)?"
rng <- paste0(
  "(?:\\(",
  num,
  "–\\)\\s?)?(?:c\\.\\s?|about\\s|less than\\s|(?:up )?to\\s)?",
  num,
  "(?:–",
  num,
  ")?(?:\\s?\\(–",
  num,
  "\\))?"
)
cnt <- "(?:\\(\\d+–\\)\\s?)?\\d+(?:–\\d+)?(?:\\s?\\(–\\d+\\))?"
dry_re <- "\\bdr(y|ying|ied)\\b"
hair_re <- paste0(flora_hair_re, "|glabr|hispid|scabrous|papill")
change_re <- "young|becoming|older|glabrescent"

# ---- organs ---------------------------------------------------------------------

sent_organs <- tribble(
  ~organ           , ~re                   ,
  "indumentum"     , "^indumentum\\b"      ,
  "bark"           , "^bark\\b"            ,
  "sapwood"        , "^sapwood\\b"         ,
  "twigs"          , "^(young )?twigs?\\b" ,
  "leaves"         , "^leaves\\b"          ,
  "inflorescences" , "^inflorescences?\\b" ,
  "flowers"        , "^flowers?\\b"        ,
  "fruits"         , "^fruits?\\b"         ,
  "seeds"          , "^seeds?\\b"
)
part_organs <- tribble(
  ~organ             , ~re                                                                                                      , ~within          ,
  "buttresses"       , "^(buttress|bole)"                                                                                       , "habit"          ,
  "branchlets"       , "^branchlets\\b"                                                                                         , "habit"          ,
  "inner bark"       , "^(inner bark|slash|exudates?|sap)\\b"                                                                   , "bark"           ,
  "heartwood"        , "^(heartwood|exudates?|sap)\\b"                                                                          , "sapwood"        ,
  "internodes"       , "^(internodes|nodes|base of young twigs|bracts|patches)\\b"                                              , "twigs"          ,
  "young leaves"     , "^(young leaves|when young)\\b"                                                                          , "leaves"         ,
  "lateral leaflets" , "^(that of (lateral|side) leaflets|lateral ones)\\b"                                                     , "leaves"         ,
  "leaflets"         , "^((central )?blades?|central ones|leaflets)\\b"                                                         , "leaves"         ,
  "petiolules"       , "^petiolules?\\b"                                                                                        , "leaves"         ,
  "petiole"          , "^petioles?\\b"                                                                                          , "leaves"         ,
  "base"             , "^base\\b"                                                                                               , "leaves"         ,
  "margin"           , "^(margins?|teeth|serrations)\\b"                                                                        , "leaves"         ,
  "acumen"           , "^acumen\\b"                                                                                             , "leaves"         ,
  "apex"             , "^apex\\b"                                                                                               , "leaves"         ,
  "midrib"           , "^midrib\\b"                                                                                             , "leaves"         ,
  "veins"            , "^((main )?lateral veins|intercostal|venation|often triveined|(conspicuous false )?intramarginal)"       , "leaves"         ,
  "leaf surface"     , "^(upper surface|lower surface|both surfaces|surface|glabrous|velutinous|pubescent|hirsute)\\b"          , "leaves"         ,
  "peduncle"         , "^peduncles?\\b"                                                                                         , "inflorescences" ,
  "pedicels"         , "^pedicels?\\b"                                                                                          , "inflorescences" ,
  "bracts"           , "^bracts?\\b"                                                                                            , "inflorescences" ,
  "bracteoles"       , "^bracteoles?\\b"                                                                                        , "inflorescences" ,
  "axes"             , "^(axis|axes|individual cymes|surface of|peduncles and)\\b"                                              , "inflorescences" ,
  "pedicels"         , "^pedicels?\\b"                                                                                          , "flowers"        ,
  "bracteoles"       , "^bracteoles?\\b"                                                                                        , "flowers"        ,
  "calyx"            , "^calyx\\b"                                                                                              , "flowers"        ,
  "corolla"          , "^corolla\\b"                                                                                            , "flowers"        ,
  "tube"             , "^tube\\b"                                                                                               , "flowers"        ,
  "central lobe"     , "^(central lobe|mid-lobe|lower lip of central lobe)\\b"                                                  , "flowers"        ,
  "upper lip lobes"  , "^lobes of upper lip\\b"                                                                                 , "flowers"        ,
  "side lobes"       , "^side lobes\\b"                                                                                         , "flowers"        ,
  "other lobes"      , "^other lobes\\b"                                                                                        , "flowers"        ,
  "posterior lip"    , "^posterior lip\\b"                                                                                      , "flowers"        ,
  "anterior lip"     , "^(anterior|upper|lower)? ?lip\\b"                                                                       , "flowers"        ,
  "lobes"            , "^(with \\d tiny )?lobes?\\b"                                                                            , "flowers"        ,
  "flower part"      , "^(apex|apices|margins?|throat|edges|outer surface|inner surface|inside|outside|glands?|hairs?|base)\\b" , "flowers"        ,
  "filaments"        , "^filaments?\\b"                                                                                         , "flowers"        ,
  "stamens"          , "^stamens?\\b"                                                                                           , "flowers"        ,
  "anthers"          , "^anthers?\\b"                                                                                           , "flowers"        ,
  "ovary"            , "^ovary\\b"                                                                                              , "flowers"        ,
  "ovules"           , "^(ovule|each locule)\\b"                                                                                , "flowers"        ,
  "style"            , "^style\\b"                                                                                              , "flowers"        ,
  "stigma"           , "^stigmas?\\b"                                                                                           , "flowers"        ,
  "fruiting calyx"   , "^(calyx|subtended|enclosed by|surrounded by|the lobes of)\\b"                                           , "fruits"         ,
  "pyrenes"          , "^with \\d.*pyrenes\\b"                                                                                  , "fruits"         ,
  "fruit wall"       , "^(pericarp|endocarp)\\b"                                                                                , "fruits"         ,
  "fruit apex"       , "^(apex|with (slight )?depression)\\b"                                                                   , "fruits"         ,
  "fruit part"       , "^(young fruit|juice)\\b"                                                                                , "fruits"
)
# "tube 2–3 mm long, 5-lobed", "apex round, smooth": back to the whole organ
whole_re <- "lobed$|lipped|fragrant|scented|sweet smell"
fruit_re <- paste0(
  "lobed$|^smooth|^glabrous|^hispid|^shiny|\\bwhen mature|",
  "^\\(?(dark|deep|pale|green|purple|brown|black|yellow|orange|[a-z]+ish)\\b|",
  "^finely ribbed"
)

split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- flora_match_organ(s, sent_organs)
    if (is.na(s_org)) {
      if (si > 1) {
        stop("Sentence with no organ: ", s)
      }
      s_org <- "habit"
    }
    parts <- part_organs |> filter(within == s_org)
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      p_org <- coalesce(flora_match_organ(pieces[pi], parts), s_org)
      chunks <- flora_split_pieces(pieces[pi], ",")
      cur <- p_org
      organs <- character(length(chunks))
      for (ci in seq_along(chunks)) {
        c_org <- flora_match_organ(chunks[ci], parts)
        # "petioles ..., hirsute" is not the blade
        if (c_org %in% "leaf surface" && cur %in% c("petiole", "petiolules")) {
          c_org <- cur
        }
        if (!is.na(c_org)) {
          # "posterior lip with two small lobes, lobes 5–6 × 6–7 mm"
          cur <- if (c_org != "lobes") {
            c_org
          } else if (cur == "stigma") {
            "stigma lobes"
          } else if (cur != "posterior lip") {
            c_org
          } else {
            cur
          }
        } else {
          lx <- str_to_lower(chunks[ci])
          cur <- case_when(
            s_org == "fruits" &
              cur == "fruit apex" &
              str_detect(lx, fruit_re) |
              p_org == "corolla" & str_detect(lx, whole_re) ~ p_org,
            s_org == "leaves" & cur == "apex" ~ "leaf surface",
            cur == "leaves" & str_detect(lx, "above|below|beneath|surfaces") ~
              "leaf surface",
            TRUE ~ cur
          )
        }
        organs[ci] <- cur
      }
      tibble(
        sentence = si,
        piece = pi,
        chunk = seq_along(chunks),
        sent_organ = s_org,
        organ = case_when(
          organs %in% c("lobes", "tube") ~
            paste(if (p_org == "calyx") "calyx" else "corolla", organs),
          TRUE ~ organs
        ),
        piece_text = pieces[pi],
        text = chunks
      )
    })
  })
}

# ---- row helpers ------------------------------------------------------------------

row <- flora_row
count_rows <- flora_count_rows
dim_rows <- \(traits2, x, em = NA_character_) {
  flora_dim_rows(traits2, x, flora_grab_dims, em)
}
cat_rows <- \(trait, x, em = NA_character_) {
  flora_cat_rows(trait, flora_drop_asides(x), dict, em)
}
raw_to <- \(r, x) if (is.null(r)) NULL else mutate(r, trait_value_raw = x)

# Leaf hairs are stated per surface: hairy when a surface is hairy, glabrous
# when both are; nothing when a state is that of young leaves or changes with
# age, is one of several alternatives ("glabrous to villous"), or is only that
# of the veins, midrib or base. Scales and glands are not hairs.
leaf_hairs <- function(piece, em) {
  lp <- str_to_lower(flora_drop_asides(piece))
  if (str_detect(lp, ", or (in|also) ")) {
    return(NULL)
  }
  lp <- str_replace_all(lp, "(except[^,]*), (which|the hairs)", "\\1 \\2")
  ch <- flora_split_pieces(lp, ",") |>
    str_subset(change_re, negate = TRUE)
  surf <- case_when(
    str_detect(ch, "both surfaces") ~ "both",
    str_detect(ch, "^upper surface|\\babove\\b") ~ "upper",
    str_detect(ch, "^lower surface|\\b(below|beneath)\\b") ~ "lower"
  )
  # "Pubescent, rarely glabrous": no surface named, so the whole blade
  if (str_detect(ch[1], "^(pubescent|hirsute)\\b")) {
    surf[1] <- "both"
  }
  surf <- vctrs::vec_fill_missing(surf, direction = "down")
  state <- map(c("upper", "lower"), \(s) {
    sc <- ch[surf %in% c(s, "both") & str_detect(ch, hair_re)]
    whole <- sc[!str_detect(sc, "\\b(veins?|venation|midrib|base)\\b|except")]
    if (any(str_detect(whole, "glabr[a-z]* (or|to)|(or|to) glabr"))) {
      return("unclear")
    }
    if (!all(str_detect(whole, "glabrous|without|sometimes|rarely"))) {
      "hairy"
    } else if (
      any(str_detect(whole, "(?<!more or less )\\bglabrous")) &&
        length(whole) == length(sc)
    ) {
      "glabrous"
    } else {
      "unclear"
    }
  })
  lv <- if ("hairy" %in% state) {
    "hairy"
  } else if (all(state == "glabrous")) {
    "glabrous"
  }
  if (!is.null(lv)) {
    row("leaf_hairs_adult_leaves", lv, em = em, raw = piece)
  }
}

lobe_em <- c(
  "corolla lobes" = "corolla lobe",
  "central lobe" = "central lobe of lower corolla lip",
  "side lobes" = "side lobes of lower corolla lip",
  "upper lip lobes" = "lobes of upper corolla lip",
  "other lobes" = "other corolla lobes",
  "posterior lip" = "posterior corolla lip",
  "anterior lip" = "lobes of anterior corolla lip"
)

score_chunk <- function(cl, block) {
  x <- cl$text
  lx <- str_to_lower(x)
  core <- str_remove(lx, "^(leaves|blades?|twigs?|flowers?|corolla|fruits?) ")
  dried <- str_detect(lx, dry_re)
  compound <- word(block, 1) %in% c("Teijsmanniodendron", "Vitex")
  em <- if (compound) "leaflet" else NA_character_
  acc <- flora_collector()
  add <- acc$add
  # "with dense hairs 2–3 mm long" is not the organ's size
  no_hair_size <- !str_detect(lx, "\\bhairs?\\b")
  size <- \(trait, keyword, em = NA_character_, notes = NA_character_) {
    g <- flora_grab(x, keyword, rng)
    if (!is.na(g) && no_hair_size) {
      g <- str_remove(g, "(?<=mm|cm|m) .*$")
      add(flora_value_rows(trait, g, em = em, notes = notes, cq_text = x))
    }
  }
  lw <- \(organ, em = NA_character_) {
    tr <- paste0(organ, c("_length", "_width"))
    if (no_hair_size) {
      add(dim_rows(tr, x, em))
    }
    size(tr[1], "long", em)
  }
  # colour chunks: no numbers, hairs, glands or marks
  colour <- \(trait, y = core, em = NA_character_) {
    y <- str_remove(y, " with (a )?(sparse |faint )?(yellow|brown).*$")
    if (!str_detect(y, paste0("\\d|gland|\\btinge|", flora_hair_re))) {
      add(raw_to(cat_rows(trait, y, em), x))
    }
  }

  switch(
    cl$organ,
    habit = {
      if (cl$piece == 1) {
        forms <- str_remove(str_extract(lx, "^[^0-9]*"), "\\(often.*$")
        add(cat_rows("plant_growth_form", forms))
        parts <- str_split_1(x, " or when climbing ")
        h <- str_extract(parts[1], paste0(rng, " m(?= (tall|high)|$)"))
        if (!is.na(h)) {
          add(flora_value_rows("plant_height", h, cq_text = x))
        }
        if (length(parts) > 1) {
          h <- str_extract(parts[2], paste0(rng, " m\\b"))
          add(flora_value_rows("plant_height_climbing_plant", h))
        }
        size(
          "plant_diameter_breast_height",
          "diameter",
          notes = "Trunk diameter scored as plant_diameter_breast_height."
        )
      } else if (str_detect(lx, "^rarely a liana")) {
        add(cat_rows("plant_growth_form", lx))
      }
      if (lx == "with or without buttresses") {
        add(cat_rows("stem_base_form", lx))
      }
    },
    buttresses = if (!str_detect(cl$piece_text, "absent|if present")) {
      add(cat_rows("stem_base_form", lx))
    },
    bark = {
      bx <- str_remove(lx, "^bark ")
      add(raw_to(cat_rows("bark_colour", bx), x))
      add(raw_to(cat_rows("bark_texture", bx), x))
    },
    twigs = {
      if (
        !str_detect(cl$sent_text, change_re) &&
          !str_detect(lx, "more or less|glabrous to|to glabrous|or glabrous")
      ) {
        add(cat_rows("stem_hairs", lx))
      }
      if (!str_detect(lx, "young")) {
        add(cat_rows("stem_shape", lx, em = "twigs"))
      }
      add(cat_rows("plant_physical_defence_structures", lx, em = "twigs"))
    },
    leaves = {
      add(cat_rows(
        "leaf_phyllotaxis",
        str_remove(core, "\\b(apparently|close to opposite).*$")
      ))
      add(cat_rows("leaf_arrangement", core))
      if (str_detect(core, "foliolate|^simple|palmately|whorls")) {
        add(cat_rows("leaf_compoundness", core))
      }
      if (str_detect(core, "palmately compound")) {
        add(cat_rows("leaf_lamina_division", core))
      }
      m <- str_match(
        core,
        paste0("(?:^|with )(", cnt, ")(-foliolate| leaflets)$")
      )
      if (!is.na(m[1, 1])) {
        add(count_rows("leaflet_count", x, m[1, 2]))
        if (str_starts(m[1, 3], "-")) {
          tri <- str_remove_all(m[1, 2], "\\([^)]*\\)") == "3"
          add(row(
            "leaf_lamina_division",
            str_remove(m[1, 1], "^with "),
            if (tri) "trifoliate" else "palmately_compound",
            raw = x
          ))
        }
      }
      if (str_detect(core, "anisophyllous")) {
        add(row(
          "leaf_heterophylly",
          "anisophyllous",
          "anisophyllous",
          cq = "sometimes",
          raw = x
        ))
      }
    },
    leaflets = ,
    `lateral leaflets` = {
      lateral <- cl$organ == "lateral leaflets"
      l_em <- if (lateral) {
        "lateral leaflets"
      } else if (cl$has_lateral) {
        "central leaflet"
      } else {
        em
      }
      add(dim_rows(
        paste0(if (compound) "leaflet" else "leaf", c("_length", "_width")),
        x,
        l_em
      ))
      if (!lateral && !str_detect(lx, "\\d|surface|above|below|beneath")) {
        sx <- str_remove(core, "^of (central|side) leaflets? ")
        add(cat_rows("leaf_shape", sx, em))
        add(cat_rows("leaf_constitution", sx, em))
      }
      if (str_detect(lx, "\\babove\\b") && !dried) {
        add(cat_rows("leaf_surface_reflectivity", lx, em))
      }
    },
    base = add(cat_rows("leaf_base_shape", lx, em)),
    margin = {
      add(cat_rows("leaf_margin", lx, em))
      add(cat_rows("leaf_margin_posture", lx, em))
      if (str_detect(lx, "lobed\\b")) {
        add(cat_rows("leaf_lobation", lx, em))
      }
    },
    apex = add(cat_rows("leaf_apex_shape", str_remove(lx, " with .*$"), em)),
    `leaf surface` = if (!dried) {
      add(cat_rows("leaf_discolority", lx, em))
      if (str_detect(lx, "above|below|beneath|surfaces") && !cl$young) {
        add(cat_rows("leaf_surface_reflectivity", lx, em))
      }
      if (str_detect(lx, "^[a-z]+$")) {
        add(cat_rows("leaf_constitution", lx, em))
      }
      side <- case_when(
        str_detect(lx, "above|^upper") ~ "upper surface",
        str_detect(lx, "below|beneath|^lower") ~ "lower surface"
      )
      if (!is.na(side) && !str_detect(lx, paste0(hair_re, "|gland|scale"))) {
        side <- paste(c(side, em[!is.na(em)]), collapse = " of ")
        add(cat_rows("leaf_surface_colour", lx, side))
        add(cat_rows("leaf_glaucousness", str_remove(lx, "whitish"), side))
      }
    },
    veins = if (!str_detect(lx, "sometimes")) {
      add(cat_rows("leaf_intramarginal_vein", lx, em))
    },
    petiole = size("petiole_length", "long"),
    peduncle = size("inflorescence_peduncle_length", "long"),
    pedicels = size("pedicel_length", "long"),
    bracts = lw("flower_bract"),
    bracteoles = lw("flower_bracteole"),
    inflorescences = {
      add(cat_rows("inflorescence_type", lx))
      size("inflorescence_length", "long")
      if (!str_detect(lx, "\\bhairs?\\b|indumentum")) {
        colour("inflorescence_colour", str_remove(lx, "^inflorescences? "))
      }
    },
    flowers = {
      add(cat_rows("flower_structural_sex_type", core))
      add(cat_rows("flower_perianth_symmetry", core))
      colour("flower_colour")
    },
    `calyx lobes` = {
      add(dim_rows(
        c("flower_sepal_length", "flower_sepal_width"),
        x,
        "calyx lobe"
      ))
      size("flower_sepal_length", "long", "calyx lobe")
    },
    corolla = {
      colour("flower_colour")
      add(cat_rows("flower_shape", core))
      # "faintly lemon-scented or without scent" (Premna serratifolia) varies
      if (!str_detect(lx, "without scent")) {
        add(cat_rows("flower_scent_production", lx))
      }
      size("flower_length", "long", "corolla")
      m <- str_match(lx, paste0("(?:^|corolla )(", cnt, ")[- ]lobed$"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_perianth_merism",
          x,
          m[1, 2],
          notes = "Corolla lobes counted."
        ))
      }
    },
    `corolla tube` = {
      add(dim_rows(c("flower_tube_length", NA), x, "corolla tube"))
      size("flower_tube_length", "long", "corolla tube")
    },
    `corolla lobes` = ,
    `central lobe` = ,
    `side lobes` = ,
    `upper lip lobes` = ,
    `other lobes` = ,
    `posterior lip` = ,
    `anterior lip` = {
      l_em <- lobe_em[[cl$organ]]
      add(dim_rows(
        c("flower_corolla_lobe_length", "flower_petal_width"),
        x,
        l_em
      ))
      if (!str_detect(lx, "×")) {
        size("flower_corolla_lobe_length", "long", l_em)
      }
      m <- str_match(lx, paste0("^lobes (", cnt, ")$"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_perianth_merism",
          x,
          m[1, 2],
          notes = "Corolla lobes counted."
        ))
      }
    },
    stamens = {
      m <- str_match(lx, paste0("^stamens (", cnt, ")$"))
      if (!is.na(m[1, 1])) {
        add(count_rows("flower_fertile_stamens_count", x, m[1, 2]))
      }
      size("flower_stamen_length", "long")
    },
    filaments = size("flower_filament_length", "long"),
    anthers = {
      size("flower_anther_length", "long")
      colour("flower_anther_colour", lx)
      add(cat_rows("flower_anther_attachment", lx))
      add(cat_rows("flower_anther_dehiscence", lx))
    },
    ovary = {
      add(cat_rows("flower_ovary_position", lx))
      size("flower_ovary_width", "(diameter|across)")
      if (str_detect(lx, "2-carpelate")) {
        add(count_rows("flower_structural_carpels_count", x, "2"))
      }
    },
    style = {
      size("flower_style_length", "long")
      colour("flower_style_colour", lx)
    },
    stigma = size("flower_stigma_length", "long"),
    fruits = if (!str_detect(lx, "immature|when young")) {
      add(cat_rows("fruit_type", core))
      if (str_detect(lx, "fleshy (exo|meso)carp")) {
        add(raw_to(cat_rows("fruit_fleshiness", "fleshy"), x))
      }
      if (lx == "indehiscent") {
        add(cat_rows("fruit_dehiscence", lx))
      }
      size("fruit_length", "long")
      # Vitex pinnata has a fresh and a dry diameter; the fresh one is kept
      if (!str_detect(lx, "when dry \\d")) {
        size(
          "fruit_width",
          "diameter",
          notes = "Diameter scored as fruit_width."
        )
      }
      m <- str_match(lx, paste0("(?:^|fruits )(", cnt, ")-seeded$"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "seeds_per_fruit",
          x,
          m[1, 2],
          unit = "{count}/{count}"
        ))
      }
      if (!dried && !str_detect(lx, "\\d|\\bcovered\\b|surface")) {
        if (
          str_detect(
            core,
            "^(glabrous|hispid|sparsely tomentose)\\b(?! (ex|but))"
          )
        ) {
          add(cat_rows("fruit_surface_hairs", str_extract(core, "^[a-z ]+")))
        }
        if (!str_detect(core, hair_re)) {
          add(cat_rows("fruit_shape", core))
        }
        add(cat_rows("fruit_surface_texture", core))
        add(cat_rows("fruit_surface_reflectivity", core))
        if (!str_detect(core, hair_re)) {
          fc <- cat_rows(
            "fruit_colour",
            str_remove(
              core,
              "^.*\\b(turning( first)?|maturing|ripening|then|later|finally)\\b"
            )
          )
          ripe <- str_detect(
            lx,
            "turning|matur|ripen|\\b(then|later|finally)\\b"
          )
          if (!is.null(fc) && !ripe) {
            fc$notes <- "Ripeness not stated (Kochummen_1995_2 question 3)."
          }
          add(raw_to(fc, x))
        }
      }
    },
    pyrenes = {
      m <- str_match(lx, paste0("(", cnt, ") one-seeded pyrenes$"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "seeds_per_fruit",
          x,
          m[1, 2],
          unit = "{count}/{count}",
          notes = "One-seeded pyrenes counted (Bramley_2011 question 3)."
        ))
      }
    },
    `fruit wall` = if (str_starts(cl$piece_text, "pericarp")) {
      g <- str_match(x, paste0("\\(?(", rng, " mm)\\)?$"))[1, 2]
      if (!is.na(g)) {
        add(flora_value_rows("fruit_wall_thickness", g))
      }
    },
    seeds = add(cat_rows("seedling_germination_location", lx))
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
    str_detect(lx, paste0(num, "\\s?(mm|cm|m)\\b")) ~ "size",
    str_detect(lx, hair_re) ~ "indumentum",
    str_detect(lx, "gland|scales|punctate") ~ "glands",
    str_detect(lx, "inserted|included|exserted|exceeding") ~ "insertion",
    str_detect(lx, "\\blobe|lobed|didynamous") ~ "division",
    str_detect(lx, "pairs?\\b|\\d") ~ "count",
    str_detect(lx, "persistent|caducous|accrescent") ~ "persistence",
    str_detect(lx, "papery|leathery|fleshy|woody|soft|hard|thick") ~ "texture",
    str_detect(lx, "raised|sunken|bullate|smooth|rough|striate") ~ "surface",
    str_detect(
      lx,
      "white|yellow|green|brown|\\bred|black|grey|purpl|orange|pink|cream|pale"
    ) ~ "colour",
    str_detect(lx, "winged|flattened|shaped|ovate|oid\\b|linear|terete|cross") ~
      "shape",
    TRUE ~ "description"
  )
}

rare_q <- c("sometimes", "rarely", "occasionally", "very rarely")

parse_description <- function(p) {
  text <- prep(p$text)
  cl <- split_clauses(text) |>
    group_by(sentence) |>
    mutate(
      sent_text = str_to_lower(paste(text, collapse = ", ")),
      has_lateral = any(organ == "lateral leaflets")
    ) |>
    group_by(sentence, piece) |>
    mutate(young = first(organ) == "young leaves") |>
    ungroup()
  cl$rows <- map(seq_len(nrow(cl)), \(i) {
    score_chunk(as.list(cl[i, ]), p$block)
  })
  # leaf hairs are read per piece, over its surface chunks
  em <- if (word(p$block, 1) %in% c("Teijsmanniodendron", "Vitex")) {
    "leaflet"
  } else {
    NA_character_
  }
  on_blade <- cl$sent_organ == "leaves" &
    cl$organ %notin%
      c("petiole", "petiolules", "midrib", "veins", "young leaves")
  for (pi in unique(cl$piece[on_blade])) {
    ids <- which(on_blade & cl$piece == pi & str_detect(cl$text, hair_re))
    h <- if (length(ids)) {
      leaf_hairs(
        paste(cl$text[on_blade & cl$piece == pi], collapse = ", "),
        em
      )
    }
    if (!is.null(h)) {
      cl$rows[[ids[1]]] <- bind_rows(
        cl$rows[[ids[1]]],
        mutate(h, trait_value_raw = paste(cl$text[ids], collapse = ", "))
      )
      cl$text[setdiff(ids, ids[1])] <- NA
    }
  }
  cl <- filter(cl, !is.na(text) | lengths(rows) > 0)
  # page of each chunk
  from <- 1L
  pos <- integer(nrow(cl))
  for (i in seq_len(nrow(cl))) {
    k <- str_locate(
      str_sub(text, from),
      fixed(str_sub(coalesce(cl$text[i], ""), 1, 25))
    )[1, 1]
    if (!is.na(k)) {
      from <- from + k - 1L
    }
    pos[i] <- from
  }
  pages <- map(
    round(pos * nchar(p$text) / nchar(text)),
    \(k) flora_page_at(p, k)
  )
  cl$pdf_page <- map_int(pages, \(x) as.integer(x[["pdf"]]))
  cl$printed_page <- map_int(pages, \(x) as.integer(x[["printed"]]))
  scored <- lengths(cl$rows) > 0
  mapped <- cl |>
    filter(scored) |>
    select(sentence, piece, pdf_page, printed_page, rows, piece_text) |>
    unnest(rows) |>
    group_by(sentence, piece, trait, entity_measured) |>
    mutate(
      cq = if_else(
        value_type == "mode" & is.na(cq) & any(cq %in% rare_q),
        "usually",
        cq
      )
    ) |>
    ungroup() |>
    select(-sentence, -piece)
  unmapped <- cl |>
    filter(!scored, !flora_label_only(text, piece_text)) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      piece_text,
      notes = flora_unmapped_note(
        case_when(
          sent_organ == "leaves" & organ %in% c("base", "margin", "apex") ~
            paste("leaf", organ),
          TRUE ~ organ
        ),
        character_of(text),
        case_when(
          str_detect(str_to_lower(text), dry_re) ~
            "colour or surface on drying (herbarium)",
          organ == "fruiting calyx" ~ "persistent calyx; candidate trait",
          organ == "calyx" ~ "whole calyx",
          organ == "veins" & str_detect(text, "pairs") ~
            "lateral vein pairs; candidate trait",
          organ == "petiolules" ~ "candidate trait",
          organ == "stamens" & str_detect(text, "inserted") ~
            "candidate trait",
          TRUE ~ ""
        )
      ),
      pdf_page,
      printed_page
    )
  bind_rows(mapped, unmapped) |>
    mutate(
      block = p$block,
      rank = p$rank,
      source_section = if (p$block %in% key_species) {
        "Description in key"
      } else {
        "Description"
      }
    )
}

# ---- descriptions and later sections -----------------------------------------------

manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c"),
  na = ""
) |>
  mutate(across(c(pdf_page, printed_page), as.integer))

# Native species described only in the key to species are scored like the
# numbered ones, in full (Vitex; user, 2026-12-27) or in a short note (user,
# 2026-12-28). The notes are unmapped rows of manual_rows.csv; the text from the
# distribution on is not a description.
key_notes <- c(
  "Callicarpa candicans",
  "Callicarpa clemensorum",
  "Callicarpa coriacea",
  "Premna clavata"
)
key_species <- c("Vitex negundo", "Vitex trifolia", key_notes)
key_paras <- manual |>
  filter(taxon_name %in% key_notes, is.na(trait)) |>
  separate_wider_regex(
    trait_value_raw,
    c(
      Description = ".*?",
      " (?=Indo-China|Endemic|Apparently endemic)",
      Annotation = ".*"
    )
  ) |>
  pivot_longer(
    c(Description, Annotation),
    names_to = "section",
    values_to = "text"
  ) |>
  transmute(
    block = taxon_name,
    rank = taxon_rank,
    section,
    text,
    pdf_page,
    printed_page,
    # each note is on one page
    line_start = list(1),
    line_pdf_page = as.list(pdf_page),
    line_printed_page = as.list(printed_page)
  )
manual <- filter(manual, taxon_name %notin% key_notes | !is.na(trait))
paras <- bind_rows(paras, key_paras)

desc_paras <- paras |>
  filter(section == "Description") |>
  mutate(text = flora_apply_fixes(text, fixes))
# Callicarpa saccata is in two parts
stopifnot(n_distinct(desc_paras$block) == 64, nrow(desc_paras) == 65)

own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  distinct()

later_unmapped <- paras |>
  filter(section %notin% c("Description", "Nomenclature")) |>
  mutate(sentence = map(text, flora_split_sentences)) |>
  unnest(sentence) |>
  transmute(
    block,
    rank,
    trait = NA_character_,
    trait_value_raw = str_squish(sentence),
    notes = flora_unmapped_note("section", "text", str_to_lower(section)),
    source_section = section,
    pdf_page,
    printed_page
  )

# ---- higher ranks, assembly ----------------------------------------------------------

taxa <- desc_paras |>
  filter(rank == "species") |>
  distinct(block, rank)
members <- taxa |>
  transmute(
    block,
    genus = word(block, 1),
    group = NA_character_,
    species = block,
    rank
  )
copied <- flora_copy_down(
  higher_rows = filter(own, rank %in% c("family", "genus")),
  own_rows = own,
  members = members
)
rejected <- attr(copied, "rejected")

out <- bind_rows(
  # a clause scored by hand is not kept as unmapped
  own |>
    anti_join(manual, by = c("block" = "taxon_name", "trait_value_raw")) |>
    mutate(rank_scored_from = NA_character_),
  copied,
  # season sentences are scored in raw/manual_rows.csv
  later_unmapped |>
    filter(!str_detect(trait_value_raw, "^Flowering ")) |>
    mutate(rank_scored_from = NA_character_)
) |>
  select(-rank) |>
  left_join(paras |> distinct(block, taxon_rank = rank), by = "block") |>
  transmute(
    taxon_name = block,
    taxon_rank,
    rank_scored_from,
    commonness_qualifier = cq,
    # a TFSS species description describes the taxon in Sabah and Sarawak;
    # copied values have no region
    population_region = if_else(
      taxon_rank == "species" & is.na(rank_scored_from) & !is.na(trait),
      "Sabah and Sarawak",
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
  ) |>
  bind_rows(manual) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  arrange(
    match(taxon_rank, c("family", "genus", "species", "subspecies")),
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

# ---- taxon flags -----------------------------------------------------------------------

n_mapped <- out |>
  filter(!is.na(trait), trait != "") |>
  count(taxon_name, name = "n_mapped_rows")
key_taxa <- manual |>
  filter(str_starts(source_section, "Key")) |>
  distinct(taxon_name, taxon_rank) |>
  mutate(
    status = "key annotation",
    flag = case_when(
      taxon_rank == "subspecies" ~
        "Subspecies described only in a key (pp. 79--80): not scored, inherits nothing; annotation kept as one unmapped row (user, 2026-12-07).",
      taxon_rank == "species" ~
        "Cultivated plant, described only in the key to species: habit (and height) scored by hand (raw/manual_rows.csv), the rest unmapped (Bramley_2011 question 5).",
      TRUE ~
        "Genus described only in the key to genera (pp. 3--13): habit scored by hand at genus rank (raw/manual_rows.csv), the rest unmapped."
    )
  )
flags <- bind_rows(
  taxa |>
    transmute(
      taxon_name = block,
      taxon_rank = rank,
      status = "accepted",
      flag = if_else(
        block %in% key_species,
        "Described only in the key to species: scored like the numbered species (Bramley_2011 question 5).",
        ""
      )
    ),
  key_taxa,
  tribble(
    ~taxon_name         , ~taxon_rank , ~status    , ~flag                                                ,
    "Premna cauliflora" , "species"   , "excluded" , "Excluded taxon (p. 49): Callicarpa stapfii."        ,
    "Premna tomentosa"  , "species"   , "doubtful" , "Doubtful taxon (p. 49), not described: not scored."
  )
) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L), .before = flag)
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
