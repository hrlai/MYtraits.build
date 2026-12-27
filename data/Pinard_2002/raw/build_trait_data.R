# Pinard_2002: extract traits from the Tree Flora of Sabah and Sarawak
# Lecythidaceae treatment (M.A. Pinard 2002, TFSS vol. 4: 101--128). Input is
# the PDF text layer (born-digital), segmented in raw/segment_source.R.
#
# Writes (run from the repository root):
#   data/Pinard_2002/raw/trait_data.csv      mapped and unmapped records
#   data/Pinard_2002/raw/unmapped_terms.csv  summary of the unmapped records
#   data/Pinard_2002/raw/taxon_flags.csv     headings processed, rank, flags
#
# Clause parser after Chai_2002 (same volume and layout): a description is
# split into sentences (one organ each), ";" pieces and "," chunks. A chunk
# takes the organ it starts with, else the organ of the chunk before it.
# Scorers run per organ; every chunk that scores nothing stays as an unmapped
# row. Later sections are kept one sentence per row; the one observation in
# them is in raw/manual_rows.csv. Keys and captions are not read. Names are as
# printed.
#
# Lecythidaceae specifics (question numbers are those of metadata.yml):
# - The hypanthium encloses the inferior ovary: its size stays unmapped
#   (question 1, after Nooteboom_2010 question 8). "Hypanthium extending into
#   pedicels 3--17 mm long" is the pedicel's length; a "pseudopedicel" is
#   hypanthium.
# - Calyx lobes "connate in bud" / "free in bud" -> flower_sepal_fusion
#   (question 2).
# - Stamen whorls, petal shape, filament fusion and bark thickness use traits
#   added to config/traits.yml on 2026-12-02 (question 4).
# - "Tufted" leaves -> clustered (question 5); "fissured" seeds -> grooved
#   (question 6).
# - Cataphylls (basal bracts of the inflorescence), staminal tube and disk
#   sizes, vein pairs and twig diameter have no trait (unmapped).
suppressPackageStartupMessages(library(tidyverse))
source("data/Pinard_2002/raw/segment_source.R")
source(".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R")

id <- "Pinard_2002"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)
dict <- dict[names(dict) %in% names(traits)]
# terms the shared dictionary lacks
dict$flower_petal_shape <- c(
  "oblanceolate" = "oblanceolate",
  "obovate" = "obovate",
  "ovate" = "ovate",
  "elliptic" = "elliptical",
  "oblong" = "oblong",
  "orbicular" = "orbicular"
)
dict$leaf_margin <- c("almost entire" = "", dict$leaf_margin)
dict$leaf_arrangement <- c(dict$leaf_arrangement, "\\btufted\\b" = "clustered")
dict$seed_shape <- c(dict$seed_shape, "globular" = "globoid")
dict$seed_surface_texture <- c(
  dict$seed_surface_texture,
  "\\bgrooved\\b|\\bfissured\\b" = "grooved",
  "\\bribbed\\b" = "ribbed"
)
dict$flower_anther_dehiscence <- c(
  "longitudinal suture" = "longitudinal_slit",
  dict$flower_anther_dehiscence
)

fixes <- read_csv(
  file.path(raw_dir, "source_fixes.csv"),
  col_types = cols(.default = "c", page = "i")
)
paras <- paras |> mutate(text = flora_apply_fixes(text, fixes, printed_page))

# ---- text preparation ---------------------------------------------------------

prep <- function(x) {
  x |>
    str_replace_all("(?<=\\d)\\s?-\\s?(?=\\d)", "–") |>
    str_replace_all("(?<=\\d)–\\s?\\)\\s?", "–)") |>
    str_replace_all("(?<=[\\d)])\\s?[x×]\\s?(?=[\\d(]|c\\.)", " × ") |>
    # "3–15-/seeded" split at a line end
    str_replace_all("(?<=\\d)- (?=(seeded|lobed)\\b)", "-") |>
    flora_norm()
}

num <- "\\d+(?:\\.\\d+)?"
rng <- paste0(
  "(?:\\(",
  num,
  "–\\)\\s?)?(?:c\\.\\s?|to\\s|up to\\s)?",
  num,
  "(?:–",
  num,
  ")?(?:\\s?\\(–",
  num,
  "\\))?"
)
cnt <- "(?:\\(\\d+–\\)\\s?)?\\d+(?:–\\d+)?(?:\\s?\\(–\\d+\\))?"

grab <- \(x, keyword) flora_grab(x, keyword, rng)
grab_dims <- \(x) flora_grab_dims(x, rng)
hedged <- \(x) str_detect(x, flora_hedge_re)
hair_re <- "pubescen|tomentose|hairy|puberul|ciliate"
dry_re <- "\\bdr(y|ying|ied)\\b"

# ---- organs ---------------------------------------------------------------------

# Sentence organs; the first sentence of a description is the habit.
sent_organs <- tribble(
  ~organ           , ~re                    ,
  "bark"           , "^bark\\b"             ,
  "sapwood"        , "^sapwood\\b"          ,
  "shoots"         , "^shoots\\b"           ,
  "twigs"          , "^twigs\\b"            ,
  "stipules"       , "^stipules\\b"         ,
  "leaves"         , "^leaves\\b"           ,
  "cataphylls"     , "^cataphylls\\b"       ,
  "inflorescences" , "^inflorescences\\b"   ,
  "flowers"        , "^flowers?\\b"         ,
  "young fruit"    , "^immature fruits?\\b" ,
  "fruits"         , "^fruits?\\b"          ,
  "seeds"          , "^seeds?\\b"
)
# Piece and chunk labels inside a sentence (first match wins)
part_organs <- tribble(
  ~organ                 , ~re                                                      ,
  "inner bark"           , "^inner (bark|white)\\b"                                 ,
  "heartwood"            , "^(heartwood|distinct from heartwood)\\b"                ,
  "buttresses"           , "^((often|sometimes) )?(with )?(short |large )?buttress" ,
  "bole"                 , "^bole\\b"                                               ,
  "crown"                , "^crown\\b"                                              ,
  "wings"                , "^wings?\\b|^slightly winged|^distinctly winged"         ,
  "young twigs"          , "^young twigs\\b"                                        ,
  "base"                 , "^(base|apex and base|base and apex)\\b"                 ,
  "margin"               , "^margin\\b"                                             ,
  "acumen"               , "^acumen\\b"                                             ,
  "apex"                 , "^apex\\b"                                               ,
  "midrib"               , "^midrib\\b"                                             ,
  "lateral veins"        , "^lateral veins\\b"                                      ,
  "intercostal venation" , "^intercostal venation\\b"                               ,
  "petiole"              , "^petiole\\b"                                            ,
  "rachis"               , "^(main )?rachis\\b"                                     ,
  "bracts"               , "^bracts\\b"                                             ,
  "pseudopedicel"        , "^(often )?extending into a pseudopedicel\\b"            ,
  "pedicels"             , "^pedicels?\\b|^(often )?extending into .*pedicel"       ,
  "articulation"         , "^articulat"                                             ,
  "flower buds"          , "^buds\\b"                                               ,
  "hypanthium"           , "^hypanthium\\b"                                         ,
  "sepals"               , "^calyx lobes?\\b|^sepals\\b|^lobes\\b|^segments\\b"     ,
  "calyx"                , "^calyx\\b"                                              ,
  "petals"               , "^petals\\b|^corolla\\b"                                 ,
  "staminal tube"        , "^(staminal|the) tube\\b"                                ,
  "stamens"              , "^stamens\\b"                                            ,
  "filaments"            , "^(free )?filaments\\b"                                  ,
  "anthers"              , "^anthers\\b"                                            ,
  "disk"                 , "^(intrastaminal )?dis[kc]\\b"                           ,
  "ovary"                , "^ovary\\b"                                              ,
  "ovules"               , "^ovules\\b"                                             ,
  "placentation"         , "^placentation\\b"                                       ,
  "style"                , "^style\\b"                                              ,
  "stigma"               , "^stigma\\b"                                             ,
  "pericarp"             , "^pericarp\\b"                                           ,
  "fruit layers"         , "^(exocarp|mesocarp|endocarp)\\b"                        ,
  "stalk"                , "^with (slender|basal) stalk\\b"                         ,
  "testa"                , "^(testa|seed coat)\\b"                                  ,
  "embryo"               , "^(embryo|endosperm)\\b"                                 ,
  "germination"          , "^germination\\b"
)
match_organ <- function(x, tab) {
  x <- str_to_lower(str_remove(x, "^and "))
  hit <- which(str_detect(x, tab$re))
  if (length(hit)) tab$organ[hit[1]] else NA_character_
}

split_clauses <- function(text) {
  # "Flowers: buds ...; hypanthium ..." -> sentence organ + pieces
  text <- str_replace_all(text, "(?<=\\. )(Flowers?):\\s", "\\1; ")
  sents <- flora_split_sentences(text)
  map_dfr(seq_along(sents), \(si) {
    s <- str_remove(sents[si], "\\.$")
    s_org <- if (si == 1) "habit" else match_organ(s, sent_organs)
    if (is.na(s_org)) {
      stop("Sentence with no organ: ", s)
    }
    pieces <- flora_split_pieces(s, ";")
    map_dfr(seq_along(pieces), \(pi) {
      p_org <- match_organ(pieces[pi], part_organs)
      if (is.na(p_org)) {
        p_org <- if (pi > 1 && s_org == "leaves") "lamina" else s_org
      }
      chunks <- flora_split_pieces(pieces[pi], ",")
      cur <- p_org
      cur_text <- chunks[1]
      map_dfr(seq_along(chunks), \(ci) {
        c_org <- if (ci == 1) p_org else match_organ(chunks[ci], part_organs)
        list(ci = ci, c_org = c_org)
      }) |>
        mutate(
          named = !is.na(c_org),
          cur = c_org,
          cur_text = if_else(named, chunks[ci], NA_character_),
          # "apex" and "base" of a fruit or bract name one chunk
          cur = if_else(
            !named &
              lag(cur) %in% c("apex", "base", "wings", "stalk") &
              s_org != "leaves",
            p_org,
            cur
          )
        ) |>
        fill(cur, cur_text) |>
        transmute(
          sentence = si,
          piece = pi,
          chunk = ci,
          sent_organ = s_org,
          organ = cur,
          named,
          organ_text = cur_text,
          piece_text = pieces[pi],
          text = chunks[ci]
        )
    })
  })
}

# ---- row helpers ------------------------------------------------------------------

row <- flora_row
num_rows <- flora_value_rows
count_rows <- flora_count_rows
cat_rows <- function(trait, x, em = NA_character_) {
  flora_cat_rows(trait, flora_drop_asides(x), dict, em)
}
add_note <- \(r, note) {
  if (is.null(r)) {
    return(NULL)
  }
  mutate(r, notes = str_squish(paste(coalesce(notes, ""), note)))
}
qn <- \(r, n) add_note(r, paste0("Pinard_2002 question ", n, "."))

# the length and width of an organ chunk ("a x b", "a long", "b diameter")
size_rows <- function(x, tr_len, tr_wid = NA_character_, em = NA_character_) {
  if (!is.null(grab_dims(x))) {
    return(flora_dim_rows(c(tr_len, tr_wid), x, grab_dims, em))
  }
  l <- grab(x, "long\\b")
  w <- if (is.na(tr_wid)) NA_character_ else grab(x, "(diameter|wide)\\b")
  bind_rows(
    if (!is.na(l)) num_rows(tr_len, l, em = em, cq_text = x),
    if (!is.na(w)) {
      num_rows(
        tr_wid,
        str_remove(w, "\\s?(diameter|wide)$"),
        em = em,
        notes = "Diameter scored as the width.",
        cq_text = x
      )
    }
  )
}

# ---- scorers --------------------------------------------------------------------

score_chunk <- function(cl) {
  raw <- cl$text
  # asides are kept apart as unmapped rows ("(exceptionally 4--6 in B.
  # hallieri)"), so they do not colour the value
  x <- as.character(flora_drop_asides(raw))
  lx <- str_to_lower(x)
  so <- cl$sent_organ
  # another taxon named in the chunk is not this taxon's value; a dried state
  # is not the living one
  if (
    hedged(lx) ||
      str_detect(x, "\\b[A-Z]\\. [a-z]{4,}\\b") ||
      (str_detect(lx, dry_re) && cl$rank_ != "family")
  ) {
    return(NULL)
  }
  acc <- flora_collector()
  add <- acc$add
  switch(
    cl$organ,
    habit = {
      add(cat_rows(
        "plant_growth_form",
        str_remove(lx, "\\s*\\b(up )?to \\d.*$|\\s*\\d.*$")
      ))
      h <- grab(x, "tall\\b")
      if (!is.na(h)) {
        add(num_rows("plant_height", h, cq_text = x))
      }
      d <- grab(x, "diameter\\b")
      if (!is.na(d)) {
        add(num_rows(
          "plant_diameter_breast_height",
          str_remove(d, "\\s?diameter$"),
          cq_text = x
        ))
      }
    },
    buttresses = add(cat_rows("stem_base_form", lx)),
    bole = add(cat_rows("stem_base_form", lx)),
    crown = if (str_detect(lx, "^crown round with spreading branches$")) {
      add(row(
        "plant_canopy_form",
        "round spreading",
        "rounded spreading",
        raw = x
      ))
    },
    bark = {
      # ground colour only: "brown with grey mottling" is brown
      ground <- str_remove(lx, "\\s*\\bwith\\b.*$")
      if (!str_detect(lx, "mottled|lenticel")) {
        add(cat_rows("bark_colour", ground))
      }
      add(cat_rows("bark_texture", lx))
      t <- grab(x, "thick\\b")
      if (!is.na(t)) {
        add(qn(
          num_rows("bark_thickness", str_remove(t, "\\s?thick$"), cq_text = x),
          4
        ))
      }
    },
    twigs = if (str_detect(lx, "^(usually )?glabrous$")) {
      add(cat_rows("stem_hairs", lx))
    },
    stipules = {
      if (cl$chunk == 1 && !str_detect(lx, "\\bor\\b")) {
        absent <- str_detect(lx, "lacking|absent")
        add(row(
          "leaf_stipule_presence",
          if (absent) "lacking" else "stipules",
          if (absent) "stipule_absent" else "stipule_present",
          raw = x
        ))
      }
      add(size_rows(x, "leaf_stipule_length", "leaf_stipule_width"))
    },
    leaves = {
      # "mostly whorled, tufted or clustered at ends of twigs" (Barringtonia)
      # gives alternatives across two traits: not scored
      if (cl$rank_ != "genus" || cl$genus_ != "Barringtonia") {
        add(
          if (str_detect(lx, "tufted")) {
            qn(cat_rows("leaf_arrangement", lx), 5)
          } else {
            cat_rows("leaf_arrangement", lx)
          }
        )
      }
      if (str_detect(lx, "\\bwhorls\\b")) {
        add(qn(row("leaf_phyllotaxis", "whorls", "whorled", raw = x), 5))
      }
      if (str_detect(lx, "^simple$")) {
        add(cat_rows("leaf_compoundness", lx))
      }
      add(cat_rows("leaf_constitution", lx))
      if (str_detect(lx, "\\bglossy\\b|\\bdull\\b")) {
        surface <- case_when(
          str_detect(lx, "above|upper surface") ~ "adaxial surface",
          str_detect(lx, "lower surface") ~ "abaxial surface"
        )
        add(cat_rows("leaf_surface_reflectivity", lx, em = surface))
      }
      add(cat_rows("leaf_glaucousness", lx))
      # whole-leaf statements only; "glabrous or hairy beneath" is an
      # alternative, "usually glabrous but sometimes hairy beneath" has a
      # commonness word on each state
      if (lx == "glabrous") {
        add(row("leaf_hairs_adult_leaves", "glabrous", raw = x))
      }
      if (lx == "usually glabrous but sometimes hairy beneath") {
        add(row(
          "leaf_hairs_adult_leaves",
          c("glabrous", "hairy"),
          cq = c("usually", "sometimes"),
          raw = x
        ))
      }
    },
    lamina = {
      if (!is.null(grab_dims(x))) {
        add(flora_dim_rows(c("leaf_length", "leaf_width"), x, grab_dims))
      } else {
        add(cat_rows("leaf_shape", lx))
      }
    },
    base = if (so == "leaves") add(cat_rows("leaf_base_shape", lx)),
    margin = if (so == "leaves") {
      add(cat_rows("leaf_margin", lx))
      add(cat_rows("leaf_margin_posture", lx))
    },
    apex = if (so == "leaves") add(cat_rows("leaf_apex_shape", lx)),
    petiole = {
      l <- grab(x, "long\\b")
      if (!is.na(l)) {
        add(num_rows("petiole_length", l, cq_text = x))
      }
      w <- grab(x, "(diameter|thick)\\b")
      if (!is.na(w)) {
        add(num_rows(
          "petiole_width",
          str_remove(w, "\\s?(diameter|thick)$"),
          cq_text = x
        ))
      }
    },
    inflorescences = {
      r <- cat_rows("inflorescence_type", lx)
      if (str_detect(lx, "terminal or borne on leafless")) {
        r <- add_note(
          r,
          "Also borne on leafless older twigs (no level for that position)."
        )
      }
      add(r)
      # "spike to 8 cm long" (Planchonia grandis)
      l <- grab(x, "long\\b")
      if (!is.na(l)) {
        add(num_rows("inflorescence_length", l, cq_text = x))
      }
    },
    rachis = {
      l <- grab(x, "long\\b")
      if (!is.na(l)) {
        em <- "inflorescence rachis"
        add(num_rows("inflorescence_length", l, em = em, cq_text = x))
        # "to 13.5 cm long (rarely to 30 cm)"
        rare <- str_match(raw, "\\((rarely) (to \\d+ cm)\\)")
        if (!is.na(rare[1, 1])) {
          add(mutate(
            num_rows("inflorescence_length", rare[1, 3], em = em),
            cq = rare[1, 2]
          ))
        }
      }
    },
    bracts = add(size_rows(x, "flower_bract_length", "flower_bract_width")),
    pedicels = {
      l <- grab(x, "long\\b")
      if (!is.na(l)) {
        add(num_rows("pedicel_length", l, cq_text = x))
      }
    },
    `flower buds` = add(size_rows(
      x,
      "bud_length",
      "bud_width",
      em = "flower bud"
    )),
    flowers = {
      add(cat_rows("flower_structural_sex_type", lx))
      # family: "radially (all Bornean species) or bilaterally symmetrical"
      if (str_detect(raw, "^radially \\(all Bornean species\\)")) {
        add(row(
          "flower_perianth_symmetry",
          "radially",
          "actinomorphic_general",
          raw = str_extract(raw, "^.*?\\)"),
          notes = "The source limits bilateral symmetry to species outside Borneo."
        ))
      } else {
        add(cat_rows("flower_perianth_symmetry", lx))
      }
      m <- str_match(lx, paste0("^(", cnt, ")-merous$"))
      if (!is.na(m[1, 1])) {
        add(count_rows("flower_perianth_merism", x, m[1, 2]))
      }
    },
    sepals = if (so == "flowers") {
      add(size_rows(
        x,
        "flower_sepal_length",
        "flower_sepal_width",
        em = "calyx lobe"
      ))
      f <- str_extract(lx, "\\b(connate|free)(?= in bud\\b)")
      if (!is.na(f) && !str_detect(lx, "\\bor\\b")) {
        add(qn(row("flower_sepal_fusion", f, em = "calyx lobe", raw = x), 2))
      }
    },
    petals = {
      add(size_rows(x, "flower_petal_length", "flower_petal_width"))
      m <- str_match(lx, paste0("^petals (", cnt, ")$"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_perianth_merism",
          x,
          m[1, 2],
          notes = "Petals counted (Mabberley_2007 question 3)."
        ))
      }
      if (!str_detect(lx, "\\d")) {
        add(qn(cat_rows("flower_petal_shape", lx), 4))
        add(cat_rows("flower_colour", lx))
      }
    },
    stamens = {
      m <- str_match(lx, paste0("\\bin (", cnt, ") whorls\\b"))
      if (!is.na(m[1, 1])) {
        add(qn(
          count_rows("flower_androecium_structural_whorls_count", x, m[1, 2]),
          4
        ))
      }
    },
    filaments = {
      l <- grab(x, "long\\b")
      if (!is.na(l)) {
        add(num_rows(
          "flower_filament_length",
          l,
          em = "free filament",
          cq_text = x
        ))
      }
      if (str_detect(lx, "^filaments fused at base")) {
        add(qn(
          row(
            "flower_filament_fusion_categorical",
            "fused",
            "connate",
            raw = x
          ),
          4
        ))
      }
    },
    anthers = {
      add(cat_rows("flower_anther_attachment", lx))
      add(cat_rows("flower_anther_orientation", lx))
      add(cat_rows("flower_anther_dehiscence", lx))
    },
    ovary = {
      # placentation is axile: one locule per carpel
      m <- str_match(lx, paste0("(?<![\\d–(])(", cnt, ")-loculed\\b"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_structural_carpels_count",
          x,
          m[1, 2],
          notes = "Ovary locules counted as carpels."
        ))
      }
      if (str_detect(lx, "\\binferior\\b")) {
        half <- str_detect(lx, "half-inferior")
        add(row(
          "flower_ovary_position",
          if (half) "inferior half-inferior" else "inferior",
          if (half) "inferior half_inferior" else "inferior",
          raw = x
        ))
      }
    },
    ovules = {
      m <- str_match(lx, paste0("(", cnt, ") per locule$"))
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "flower_ovules_per_functional_carpel_count",
          x,
          m[1, 2],
          notes = "Ovules per locule."
        ))
      }
    },
    placentation = if (str_detect(lx, "\\baxial$")) {
      add(row("flower_gynoecium_placentation", "axial", "axile", raw = x))
    },
    style = {
      l <- grab(x, "long\\b")
      if (!is.na(l)) {
        add(num_rows("flower_style_length", l, cq_text = x))
      }
      if (str_detect(lx, "\\bfiliform\\b")) {
        add(row("flower_style_shape", "filiform", raw = x))
      }
    },
    fruits = {
      add(size_rows(x, "fruit_length", "fruit_width"))
      ls <- str_replace(lx, "^3–more-seeded$", "3-seeded")
      m <- str_match(ls, paste0("(?<![\\d–(])(", cnt, ")-seeded$"))
      if (!is.na(m[1, 1])) {
        r <- count_rows("seeds_per_fruit", x, m[1, 2], unit = "{count}/{count}")
        if (ls != lx) {
          r$value_type <- "minimum"
        }
        add(r)
      }
      add(cat_rows("fruit_type", lx))
      if (lx == "fleshy") {
        add(cat_rows("fruit_fleshiness", lx))
      }
      if (lx == "dull") {
        add(qn(row("fruit_surface_reflectivity", "dull", raw = x), 4))
      }
      if (lx == "glabrous") {
        add(cat_rows("fruit_surface_hairs", lx))
      }
      if (!str_detect(lx, "\\d.*(cm|mm)|when young|at base$")) {
        ridged <- str_replace(lx, "with \\d ridges", "ridged")
        add(cat_rows("fruit_shape", lx))
        add(cat_rows("fruit_surface_texture", str_remove(ridged, "^\\d-")))
      }
    },
    pericarp = if (so == "fruits") {
      t <- grab(x, "thick\\b")
      if (!is.na(t)) {
        add(num_rows(
          "fruit_wall_thickness",
          str_remove(t, "\\s?thick$"),
          em = "pericarp",
          cq_text = x
        ))
      }
      if (lx == "fleshy") {
        add(cat_rows("fruit_fleshiness", lx))
      }
      if (lx == "pericarp mostly shiny") {
        add(qn(
          row("fruit_surface_reflectivity", "shiny", cq = "mostly", raw = x),
          4
        ))
      }
      if (str_detect(lx, "^(pericarp )?fibrous$")) {
        add(qn(
          row("fruit_constitution", "fibrous", em = "pericarp", raw = x),
          4
        ))
      }
    },
    seeds = {
      add(size_rows(x, "seed_length", "seed_width"))
      m <- str_match(lx, "^seeds (\\d)( per fruit)?$")
      if (!is.na(m[1, 1])) {
        add(count_rows(
          "seeds_per_fruit",
          x,
          m[1, 2],
          unit = "{count}/{count}"
        ))
      }
      if (!str_detect(lx, "\\d.*(cm|mm)|\\bor angular\\b")) {
        add(cat_rows("seed_shape", lx))
        tx <- cat_rows("seed_surface_texture", lx)
        add(if (str_detect(lx, "fissured")) qn(tx, 6) else tx)
      }
    },
    testa = add(cat_rows("seed_colour", lx)),
    germination = if (cl$rank_ == "genus") {
      add(cat_rows("seedling_germination_location", lx))
    }
  )
  out <- bind_rows(acc$rows())
  if (!nrow(out)) {
    return(NULL)
  }
  out |> mutate(trait_value_raw = coalesce(trait_value_raw, raw))
}

size_units <- c("mm", "cm", "m")
rare_q <- c("sometimes", "rarely", "occasionally")

parse_description <- function(p) {
  text <- prep(p$text)
  cl <- split_clauses(text)
  cl$id <- seq_len(nrow(cl))
  cl$rank_ <- p$rank
  cl$genus_ <- word(p$block, 1)
  cl$rows <- map(cl$id, \(i) {
    r <- score_chunk(as.list(cl[i, ]))
    # a chunk that inherits its organ gives a size only when the number comes
    # first ("2--4 x 1--2 cm")
    if (
      !is.null(r) &&
        !cl$named[i] &&
        cl$chunk[i] > 1 &&
        !str_detect(str_to_lower(cl$text[i]), "^((up )?to |c\\. ?)?[\\d(]")
    ) {
      r <- filter(r, unit %notin% size_units)
    }
    r
  })
  # locate each chunk after the previous one for its page
  pos <- integer(nrow(cl))
  from <- 1L
  for (i in cl$id) {
    k <- str_locate(str_sub(text, from), fixed(str_sub(cl$text[i], 1, 25)))[1]
    from <- if (is.na(k)) from else from + k - 1L
    pos[i] <- from
  }
  pages <- map(
    round(pos * nchar(p$text) / nchar(text)),
    \(k) flora_page_at(p, k)
  )
  cl$pdf_page <- map_int(pages, \(x) as.integer(x[["pdf"]]))
  cl$printed_page <- map_int(pages, \(x) as.integer(x[["printed"]]))

  mapped <- cl |>
    filter(!map_lgl(rows, is.null)) |>
    select(id, sentence, piece, piece_text, pdf_page, printed_page, rows) |>
    unnest(rows)
  # only the first size of a trait in a piece is scored ("3--6 mm diameter at
  # base, increasing to 10 mm"); later sizes stay unmapped
  mapped <- mapped |>
    group_by(sentence, piece, trait, entity_measured) |>
    filter(unit %notin% size_units | id == first(id)) |>
    # a state printed next to a rarer one is the usual state
    mutate(
      cq = if_else(
        value_type == "mode" & is.na(cq) & any(cq %in% rare_q),
        "usually",
        cq
      )
    ) |>
    ungroup()
  # asides inside a scored chunk are kept as unmapped rows
  asides <- cl |>
    filter(id %in% mapped$id) |>
    mutate(text = str_extract_all(text, "\\([^()]*[a-z]{3,}[^()]*\\)")) |>
    unnest(text) |>
    mutate(aside = TRUE)
  unmapped <- bind_rows(
    cl |>
      filter(id %notin% mapped$id, !flora_label_only(text, piece_text)) |>
      mutate(aside = FALSE),
    asides
  ) |>
    transmute(
      trait = NA_character_,
      trait_value_raw = text,
      notes = flora_unmapped_note(
        case_when(
          organ == "lamina" ~ "leaf blade",
          organ %in%
            c(
              "margin",
              "acumen",
              "midrib",
              "lateral veins",
              "intercostal venation"
            ) ~ paste("leaf", organ),
          organ %in% c("base", "apex", "wings") ~ paste(sent_organ, organ),
          TRUE ~ organ
        ),
        flora_unmapped_character(text),
        case_when(
          aside ~ "aside in a scored clause",
          hedged(text) ~ "hedged",
          str_detect(text, dry_re) ~ "colour or state on drying",
          organ == "hypanthium" &
            str_detect(
              text,
              "\\d.*mm"
            ) ~ "candidate flower_hypanthium_length / _diameter (Pinard_2002 question 1)",
          organ == "staminal tube" &
            str_detect(text, "\\d") ~ "staminal tube length; candidate trait",
          organ == "disk" & str_detect(text, "\\d") ~ "disk height",
          organ == "cataphylls" &
            str_detect(
              text,
              "\\d"
            ) ~ "cataphyll size; candidate trait (question 7)",
          organ == "twigs" &
            str_detect(text, "diameter") ~ "twig diameter; candidate trait",
          organ == "rachis" &
            str_detect(
              text,
              "diameter"
            ) ~ "inflorescence rachis diameter; candidate trait",
          organ == "lateral veins" &
            str_detect(text, "pairs") ~ "lateral vein pairs; candidate trait",
          TRUE ~ ""
        )
      ),
      pdf_page,
      printed_page
    )
  bind_rows(select(mapped, -id, -sentence, -piece), unmapped) |>
    mutate(block = p$block, rank = p$rank, source_section = "Description")
}

# ---- descriptions and later sections ------------------------------------------------

desc_paras <- paras |> filter(section == "Description")
own <- map_dfr(seq_len(nrow(desc_paras)), \(i) {
  parse_description(desc_paras[i, ])
})

later_unmapped <- paras |>
  filter(section %notin% c("Description", "Nomenclature")) |>
  mutate(sentence = map(text, flora_split_sentences)) |>
  select(block, rank, section, pdf_page, printed_page, sentence) |>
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

# ---- higher ranks, assembly -------------------------------------------------------

taxa <- paras |>
  filter(rank %notin% c("family", "genus")) |>
  distinct(block, rank) |>
  mutate(
    genus = word(block, 1),
    species = word(block, 1, 2),
    has_description = block %in% desc_paras$block
  )
members <- taxa |>
  filter(has_description) |>
  transmute(block, genus, group = NA_character_, species, rank)
copied <- flora_copy_down(
  higher_rows = own |> filter(rank %in% c("family", "genus"), !is.na(trait)),
  own_rows = own |> filter(rank %notin% c("family", "genus")),
  members = members
)
rejected <- attr(copied, "rejected")
# "Fruits unknown" (B. havilandii) and "Seeds unknown" (B. pendula) block
# copy-down of those organs. B. sarawakensis is known only from immature fruits.
copied <- copied |>
  filter(
    !(block == "Barringtonia havilandii" & str_detect(trait, "^(fruit|seed)")),
    !(block == "Barringtonia pendula" & str_detect(trait, "^seed"))
  )

out <- bind_rows(own, copied, later_unmapped) |>
  left_join(select(taxa, block, taxon_rank = rank), by = "block") |>
  transmute(
    taxon_name = block,
    taxon_rank = coalesce(taxon_rank, rank),
    rank_scored_from,
    commonness_qualifier = cq,
    # a TFSS species description describes the species in Sabah and Sarawak
    population_region = if_else(
      taxon_rank %notin%
        c("family", "genus") &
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
  bind_rows(
    read_csv(
      file.path(raw_dir, "manual_rows.csv"),
      col_types = cols(
        .default = "c",
        pdf_page = "i",
        printed_page = "i"
      ),
      na = ""
    )
  ) |>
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

write_csv(out, file.path(raw_dir, "trait_data.csv"), na = "")
write_csv(
  flora_unmapped_summary(out),
  file.path(raw_dir, "unmapped_terms.csv"),
  na = ""
)

taxa |>
  left_join(
    out |>
      filter(!is.na(trait), trait != "") |>
      count(taxon_name, name = "n_mapped_rows"),
    by = c("block" = "taxon_name")
  ) |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status = "accepted",
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag = case_when(
      !has_description ~
        "No description at species rank: its one infraspecific taxon in the region is described.",
      rank != "species" ~
        "The only infraspecific taxon of its species in the region; carries the description.",
      block == "Barringtonia havilandii" ~
        "'Fruits unknown': no fruit or seed values copied down.",
      block == "Barringtonia pendula" ~
        "'Seeds unknown': no seed values copied down.",
      block == "Barringtonia sarawakensis" ~
        "Only immature fruits described: fruit size and shape unmapped.",
      TRUE ~ ""
    )
  ) |>
  write_csv(file.path(raw_dir, "taxon_flags.csv"), na = "")
