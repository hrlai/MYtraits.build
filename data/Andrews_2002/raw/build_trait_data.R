# Andrews_2002: extract traits from the Tree Flora of Sabah and Sarawak
# Aquifoliaceae treatment (Susyn Andrews 2002, TFSS vol. 4: 1--27). Input is
# the PDF text layer (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Andrews_2002/raw/trait_data.csv      mapped and unmapped records
#   data/Andrews_2002/raw/unmapped_terms.csv  summary of unmapped records
#   data/Andrews_2002/raw/taxon_flags.csv     headings, rank and flags
#
# Clause parser after Tawan_2004: each description is split into sentences (one
# organ each), ";" pieces and "," chunks. A chunk takes the organ it starts
# with, else the organ of its piece or sentence; a list of alternatives of one
# organ ("ovate, broadly ovate or oblong-ovate") stays one clause. Every clause
# that scores nothing stays as an unmapped row.
#
# Aquifoliaceae specifics:
# - Male and female flowers often differ in number of parts ("males
#   4--5-merous; females 10--12-merous"): kept apart in entity_measured.
# - Thirteen species are described only in the key to species: scored like the
#   numbered ones (raw/manual_rows.csv, flora_key_paras()).
# - Organs printed as unknown block copy-down of that organ; size, shape,
#   surface and colour of immature fruits are not scored.
# - Pyrenes (stones) are not counted as seeds (question 1).
suppressPackageStartupMessages(library(tidyverse))
source("data/Andrews_2002/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

raw_dir <- "data/Andrews_2002/raw"
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms of this treatment not in the shared dictionary
local_terms <- list(
  plant_growth_form = c("\\bclimbing$" = "climber"),
  plant_growth_substrate = c("\\bterrestrial\\b" = "terrestrial"),
  stem_growth_habit = c("\\berect shrub\\b" = "erect"),
  stem_branching_form = c("\\bmultistemmed\\b" = "multi-stemmed"),
  leaf_margin = c("\\bteeth\\b" = "toothed"),
  leaf_glaucousness = c("\\bsomewhat glaucous\\b" = "subglaucous"),
  leaf_petiole_presence = c("\\b(sub)?sessile\\b" = "petiole_absent"),
  fruit_type = c("\\bberry-like\\b" = ""),
  flower_gynoecium_placentation = c("\\bpendent from the apex\\b" = "apical")
)
for (t in names(local_terms)) {
  dict[[t]] <- c(local_terms[[t]], dict[[t]])
}

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)

# ---- organs -------------------------------------------------------------------

sent_organs <- bind_rows(
  tribble(
    ~organ     , ~re            ,
    "sapwood"  , "^sapwood\\b"  ,
    "stipules" , "^stipules\\b" ,
    "sepals"   , "^sepals\\b"   ,
    "foliage"  , "^other\\b"
  ),
  flora_sent_organs
)
leaf_organs <- bind_rows(
  tribble(
    ~organ              , ~re                     ,
    "intercostal veins" , "^intercostal venation"
  ),
  flora_part_organs
)
other_organs <- bind_rows(
  tribble(
    ~organ           , ~re                                                       ,
    "buttresses"     , "^(often |rarely |without )?(with )?([a-z]+ )*buttresses" ,
    "sap"            , "^sap\\b"                                                 ,
    "new growth"     , "^new growth\\b"                                          ,
    "twigs"          , "^older twigs\\b"                                         ,
    "male flowers"   , "^males?\\b"                                              ,
    "female flowers" , "^females?\\b"                                            ,
    "sepals"         , "^sepals\\b"                                              ,
    "petals"         , "^petals\\b"                                              ,
    "stamens"        , "^stamens\\b"                                             ,
    "disc"           , "^disk\\b"                                                ,
    "pyrenes"        , "^pyrenes\\b"
  ),
  # leaf parts; "apex" of another organ stays with it
  filter(flora_part_organs, organ %notin% c("base", "margin", "apex"))
)

dims_re <- "\\d.*×.*\\bcm\\b"
split_clauses <- function(text) {
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- if (si == 1) "habit" else flora_match_organ(s, sent_organs)
    if (is.na(s_org)) {
      stop("Sentence with no organ: ", s)
    }
    parts <- if (s_org == "leaves") leaf_organs else other_organs
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      start <- if (s_org == "leaves" && pi > 1) "lamina" else s_org
      cur <- coalesce(flora_match_organ(pieces[pi], parts), start)
      chunks <- flora_split_pieces(pieces[pi], ",")
      own <- map_chr(chunks, flora_match_organ, parts)
      owners <- accumulate(own, \(a, b) coalesce(b, a), .init = cur)[-1]
      # one clause per run of alternatives
      listed <- owners %in%
        c("habit", "lamina", "base", "margin", "apex") |
        owners == "leaves" & str_detect(chunks, "alternate|opposite")
      size <- str_detect(chunks, dims_re)
      joined <- listed &
        lag(listed, default = FALSE) &
        owners == lag(owners, default = "") &
        size == lag(size, default = FALSE)
      tibble(piece = pi, chunk = cumsum(!joined), organ = owners, chunks) |>
        summarise(
          text = paste(chunks, collapse = ", "),
          .by = c(piece, chunk, organ)
        ) |>
        mutate(piece_text = pieces[pi])
    }) |>
      mutate(sentence = si, sent_organ = s_org, sent_text = s)
  })
}

# ---- scorers ------------------------------------------------------------------

row <- flora_row
cat_rows <- function(trait, x, em = NA_character_) {
  flora_cat_rows(trait, x, dict, em)
}
len_rows <- function(trait, x, keyword = "long\\b", em = NA_character_) {
  l <- flora_grab(x, keyword)
  if (!is.na(l)) flora_value_rows(trait, l, em = em, cq_text = x)
}
# "males (3–)4(–5)-merous"
merism_rows <- function(x, em) {
  n <- str_match(x, "([\\d(][\\d()–]*)-merous")[, 2]
  if (!is.na(n)) {
    flora_count_rows("flower_perianth_merism", x, n, em = em, cq_text = n)
  }
}
# state of a dried specimen
dry_re <- "\\bdr(y|ying|ied)\\b"
drop_dry <- function(lx) {
  str_remove(lx, " and ([a-z]+ )+when dried$| and drying [a-z ]+$")
}
colour_re <- paste0(
  "^(fruits? |flowers |bark |opening )?((males|females|dull|dark|light|pale|",
  "deep|to|or|and|glossy|blackish|black|whitish|white|cream|creamy|yellow|",
  "yellowish|green|greenish|olive-green|brown|brownish|red|reddish|",
  "purplish|purple|purple-red|orange|pink|scarlet|silvery|grey|greyish)",
  "( |$))+$"
)
# colours of a part ("with pink on reverse of lobes", "edged with white")
part_colour_re <- " (with|to purple-tinged|edged with) .*$|^white inside$"

# Leaf hairs from the first piece of the leaf sentence: "glabrous above,
# glabrous and punctate below" is glabrous, "glabrous above" alone or "usually
# glabrous" is not scored; hairs on the midrib are added by flora_finalise().
leaf_hairs <- function(piece) {
  ch <- flora_split_pieces(str_to_lower(piece), ",")
  ch <- ch[str_detect(ch, paste0("glabrous|", flora_hair_re))]
  if (any(str_detect(ch, paste0("\\bor\\b|", flora_qual_re)))) {
    # "puberulous, rarely glabrous above, less so below" (I. zygophylla)
    if (any(str_detect(ch, "^puberulous$"))) {
      return(cat_rows("leaf_hairs_adult_leaves", paste(ch, collapse = ", ")))
    }
    return(NULL)
  }
  above <- str_detect(ch, "\\babove\\b")
  below <- str_detect(ch, "\\bbelow\\b")
  if (any(!above & !below) || any(above) && any(below)) {
    row(
      "leaf_hairs_adult_leaves",
      "glabrous",
      raw = paste(ch, collapse = ", ")
    )
  }
}

score_chunk <- function(cl) {
  x <- cl$text
  lx <- drop_dry(str_to_lower(x))
  if (str_detect(lx, paste0(dry_re, "|when young|new growth"))) {
    return(NULL)
  }
  em <- switch(
    cl$organ,
    `male flowers` = "male flower",
    `female flowers` = "female flower",
    NA_character_
  )
  is_colour <- str_detect(str_remove(lx, part_colour_re), colour_re)
  out <- switch(
    cl$organ,
    habit = bind_rows(
      map(
        c(
          "plant_growth_form",
          "plant_growth_substrate",
          "stem_growth_habit",
          "leaf_phenology"
        ),
        # "often" is about the stems of the tree
        \(t) cat_rows(t, str_remove(lx, "often multistemmed "))
      ),
      if (str_detect(lx, "multistemmed")) {
        cat_rows("stem_branching_form", "often multistemmed")
      },
      # its own chunk: "occasionally epiphytic" is not of the height
      len_rows(
        "plant_height",
        str_extract(
          str_remove(x, "often multistemmed "),
          "[^,]*\\d\\)? m\\b[^,]*?(?= or |,|$)"
        ),
        "(tall|high)?\\b"
      ),

      if (str_detect(lx, "^glabrous climber")) glabrous_plant(x)
    ),
    bole = ,
    buttresses = cat_rows("stem_base_form", lx),
    bark = bind_rows(
      if (is_colour) {
        cat_rows("bark_colour", str_remove(lx, part_colour_re))
      },
      cat_rows("bark_texture", lx)
    ),
    twigs = if (!str_detect(lx, "later")) cat_rows("stem_hairs", lx),
    stipules = if (str_detect(lx, "^stipules")) {
      row("leaf_stipule_presence", "stipules", "stipule_present", raw = x)
    },
    leaves = bind_rows(
      cat_rows("leaf_phyllotaxis", lx),
      if (lx == "leaves simple") cat_rows("leaf_compoundness", lx),
      cat_rows("leaf_phenology", lx),
      cat_rows("leaf_petiole_presence", lx),
      cat_rows("leaf_constitution", lx),
      cat_rows(
        "leaf_surface_reflectivity",
        lx,
        em = if (str_detect(lx, "above")) "adaxial surface" else NA
      ),
      cat_rows("leaf_glaucousness", lx, em = "lower surface"),
      if (str_detect(lx, paste0("glabrous|", flora_hair_re))) {
        leaf_hairs(cl$piece_text)
      },
      if (str_detect(lx, "punctate")) {
        row(
          NA,
          NA,
          notes = flora_unmapped_note("leaves", "glands", "candidate trait"),
          raw = x
        )
      }
    ),
    lamina = if (str_detect(x, dims_re)) {
      flora_dim_rows(c("leaf_length", "leaf_width"), x, flora_grab_dims)
    } else {
      cat_rows("leaf_shape", lx)
    },
    base = cat_rows("leaf_base_shape", lx),
    margin = bind_rows(
      cat_rows("leaf_margin", lx),
      cat_rows("leaf_margin_posture", lx)
    ),
    apex = cat_rows("leaf_apex_shape", lx),
    petiole = len_rows("petiole_length", x),
    inflorescences = cat_rows("inflorescence_type", lx),
    infructescences = {
      r <- cat_rows("inflorescence_type", lx)
      if (!is.null(r)) {
        mutate(
          r,
          notes = paste(
            "Read from the infructescence; inflorescences unknown",
            "(Andrews_2002 question 3)."
          )
        )
      }
    },
    flowers = ,
    `male flowers` = ,
    `female flowers` = bind_rows(
      cat_rows(
        "inflorescence_type",
        lx,
        em = str_replace(em, "flower", "inflorescence")
      ),
      merism_rows(x, em),
      if (is_colour) {
        cat_rows("flower_colour", str_remove(lx, part_colour_re), em)
      },
      cat_rows("flower_scent_production", lx),
      cat_rows("flower_perianth_symmetry", lx),
      if (str_detect(lx, "^unisexual")) {
        cat_rows("flower_structural_sex_type", "unisexual")
      },

      cat_rows("sex_type", lx)
    ),
    sepals = cat_rows("flower_sepal_fusion", lx),
    petals = bind_rows(
      cat_rows("flower_petal_fusion", lx),
      if (str_detect(x, "^petals [(\\d]")) {
        n <- str_extract(x, "[(\\d][\\d()–]+")
        flora_count_rows("flower_perianth_merism", x, n, cq_text = n)
      }
    ),
    stamens = if (str_detect(lx, "^stamens slightly adherent")) {
      row(
        "flower_filament_fusion_categorical",
        "adherent to corolla",
        "adnate",
        raw = x
      )
    },
    anthers = bind_rows(
      cat_rows("flower_anther_orientation", lx),
      cat_rows("flower_anther_dehiscence", lx)
    ),
    ovary = bind_rows(
      cat_rows("flower_ovary_position", lx),
      if (str_detect(lx, "loculed")) {
        n <- str_extract(x, "^[\\d()–]+")
        flora_count_rows(
          "flower_structural_carpels_count",
          x,
          n,
          notes = "Ovary locules counted as carpels.",
          cq_text = n
        )
      }
    ),
    ovule = bind_rows(
      cat_rows("flower_gynoecium_placentation", lx),
      if (str_detect(lx, "per locule")) {
        n <- str_extract(x, "\\d[\\d()–]+")
        flora_count_rows(
          "flower_ovules_per_functional_carpel_count",
          x,
          n,
          notes = "Ovules per locule.",
          cq_text = n
        )
      }
    ),
    fruits = score_fruit(cl, x, lx, is_colour),
    pericarp = cat_rows("fruit_constitution", lx, em = "pericarp")
  )
  if (is.null(out) || !nrow(out)) {
    return(NULL)
  }
  # the whole chunk; a size keeps the measurement as its raw text
  whole <- out$value_type == "mode" &
    out$trait %notin% "leaf_hairs_adult_leaves" |
    str_detect(coalesce(out$unit, ""), "count")
  mutate(out, trait_value_raw = if_else(whole, x, trait_value_raw))
}

glabrous_plant <- function(x) {
  map(c("stem_hairs", "leaf_hairs_adult_leaves"), \(t) {
    row(
      t,
      "glabrous",
      notes = "Stated for the whole plant (Andrews_2002 question 4).",
      raw = x
    )
  }) |>
    bind_rows()
}

misprint <- "0.5–0.8 mm diameter"
score_fruit <- function(cl, x, lx, is_colour) {
  # the last colour of "red ripening black" is the ripe one
  ripe <- str_remove(lx, "^.*ripening (to )?")
  colour <- if (is_colour || ripe != lx) cat_rows("fruit_colour", ripe)
  if (str_detect(cl$sent_text, "^Fruits \\((very )?(immature|unripe)")) {
    return(if (ripe != lx) colour)
  }
  lx <- as.character(flora_drop_asides(lx))
  bind_rows(
    cat_rows("fruit_type", lx),
    cat_rows("fruit_shape", lx),
    if (x != misprint) flora_size_rows("fruit_length", "fruit_width", x),
    colour,
    cat_rows("fruit_surface_texture", lx),
    cat_rows("fruit_surface_reflectivity", lx)
  )
}

parse_description <- function(p) {
  # "Flowers: males ..." lists the sexes
  text <- flora_norm(str_replace(p$text, "(?<=\\. Flowers):", ";"))
  cl <- split_clauses(text)
  cl$rows <- map(seq_len(nrow(cl)), \(i) score_chunk(as.list(cl[i, ])))
  cl <- flora_chunk_pages(cl, text, p)
  scored <- !map_lgl(cl$rows, is.null)
  mapped <- cl |>
    filter(scored) |>
    select(sentence, piece, pdf_page, printed_page, piece_text, rows) |>
    unnest(rows) |>
    # an unqualified state beside a rarer one is the usual state
    mutate(
      cq = flora_usually(cq, value_type == "mode"),
      # not beside "more often" (I. spicata)
      cq = if ("more often" %in% cq) na_if(cq, "usually") else cq,

      .by = c(sentence, piece, trait, entity_measured)
    ) |>
    select(-sentence, -piece)
  unmapped <- cl |>
    filter(!scored, !flora_label_only(text, piece_text)) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      piece_text,
      notes = flora_unmapped_note(
        if_else(
          sent_organ == "leaves" & organ != "leaves",
          paste("leaf", organ),
          organ
        ),
        flora_character_of(text),
        case_when(
          str_detect(text, "\\b(unknown|not seen)\\b") ~ "organ unknown",
          text == misprint ~
            "likely misprint; not scored (Andrews_2002 question 2)",
          str_detect(text, dry_re) ~ "dried specimen",
          str_detect(sent_text, "^Fruits \\((very )?(immature|unripe)") ~
            "immature",
          .default = NA_character_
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

# ---- descriptions and later sections ------------------------------------------

manual <- read_csv(
  file.path(raw_dir, "manual_rows.csv"),
  col_types = cols(.default = "c"),
  na = ""
) |>
  mutate(across(c(pdf_page, printed_page), as.integer))

# Native species described in full, but only in the key to species, are scored
# like the numbered ones (user, 2026-12-27).
key_species <- manual$taxon_name[manual$taxon_rank == "species"]
key_paras <- flora_key_paras(
  manual,
  key_species,
  from = paste0(
    "(Terrestrial shrub|Epiphyte|Glabrous climber|Epiphytic shrub|Shrub|",
    "Treelet)( or [a-z ]+)?( to|\\. Leaves)|Shrub less|Treelet less|",
    "Shrub or small treelet less"
  ),
  until = paste0(
    "Found in|Endemic to|In (hillsides|open|primary)|On (montane|summits)|",
    "Occurring in"
  )
)
# the description of I. renae crosses to the next page
renae <- which(
  key_paras$block == "Ilex renae" & key_paras$section == "Description"
)
turn <- str_locate(key_paras$text[renae], "glabrous, not channelled")[, 1]
key_paras$line_start[[renae]] <- c(1, turn)
key_paras$line_pdf_page[[renae]] <- c(15L, 16L)
key_paras$line_printed_page[[renae]] <- c(8L, 9L)
manual <- filter(manual, taxon_name %notin% key_species)
paras <- bind_rows(paras, key_paras)

desc_paras <- paras |>
  filter(section == "Description") |>
  mutate(text = flora_apply_fixes(text, fixes, printed_page))
stopifnot(!anyDuplicated(desc_paras$block))
own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
}) |>
  distinct()

# one unmapped row per sentence
later <- paras |>
  filter(section %notin% c("Description", "Nomenclature")) |>
  mutate(trait_value_raw = map(text, flora_split_sentences)) |>
  select(block, section, pdf_page, printed_page, trait_value_raw) |>
  unnest(trait_value_raw) |>
  filter(str_detect(trait_value_raw, "[a-z]")) |>
  transmute(
    block,
    trait = NA_character_,
    trait_value_raw = str_squish(trait_value_raw),
    notes = flora_unmapped_note("section", "text", str_to_lower(section)),
    source_section = section,
    pdf_page,
    printed_page
  )

# ---- copy-down and assembly ---------------------------------------------------

taxa <- desc_paras |>
  filter(rank %in% c("species", "variety")) |>
  transmute(
    block,
    genus = "Ilex",
    group = NA_character_,
    species = word(block, 1, 2),
    rank,
    text
  )
copied <- flora_copy_down(
  higher_rows = filter(own, rank %in% c("family", "genus")),
  own_rows = own,
  members = select(taxa, -text)
)
fruits_unknown <- taxa$block[str_detect(
  taxa$text,
  "Fruits unknown|fruits not seen"
)]
flowers_unknown <- taxa$block[str_detect(taxa$text, "Inflorescences unknown")]
copied <- copied |>
  filter(
    !(block %in% fruits_unknown & str_detect(trait, "^(fruit|seed)")),
    !(block %in% flowers_unknown & str_detect(trait, "^(flower|inflor)"))
  )

out <- bind_rows(own, copied, later) |>
  left_join(distinct(paras, block, taxon_rank = rank), by = "block") |>
  transmute(
    taxon_name = block,
    taxon_rank,
    rank_scored_from,
    commonness_qualifier = cq,
    # a TFSS species description describes the taxon in Sabah and Sarawak;
    # copied values have no region
    population_region = if_else(
      taxon_rank %in%
        c("species", "variety") &
        is.na(rank_scored_from) &
        !is.na(trait),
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
  filter(!is.na(trait)) |>
  count(taxon_name, name = "n_mapped_rows")
flags <- bind_rows(
  desc_paras |>
    transmute(
      taxon_name = block,
      taxon_rank = rank,
      status = "accepted",
      flag = str_squish(paste(
        case_when(
          block %in% key_species ~
            "Described only in the key to Ilex species (pp. 3--9), in full: scored like the numbered species.",
          rank == "variety" ~
            "The only variety in the region: it carries the description of the species.",
          .default = ""
        ),
        if_else(
          block %in% fruits_unknown,
          "Fruits unknown: no fruit value copied down.",
          ""
        ),
        if_else(
          block %in% flowers_unknown,
          "Inflorescences unknown: no flower or inflorescence value copied down.",
          ""
        )
      ))
    ),
  tibble(
    taxon_name = "Ilex celebensis",
    taxon_rank = "species",
    status = "accepted",
    flag = "No description at species rank: see var. ranauana."
  ),
  tibble(
    taxon_name = paste("Ilex spicata var.", c("spicata", "harmsiana")),
    taxon_rank = "variety",
    status = "key annotation",
    flag = "Variety described only in a key to varieties: not scored, inherits nothing; annotation kept as one unmapped row (user, 2026-12-07)."
  )
) |>
  left_join(n_mapped, by = "taxon_name") |>
  mutate(n_mapped_rows = coalesce(n_mapped_rows, 0L), .before = flag)
write_csv(flags, file.path(raw_dir, "taxon_flags.csv"), na = "")
