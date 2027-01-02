# Run from the repository root: uvr run .github/skills/extract-traits-from-floras-my/scripts/test-flora-qa.R
# flora_make_data() and the flora_qa() min_gt_max check, on a dataset written
# to a temporary folder (both read data/<id>/raw/trait_data.csv).
source(".github/skills/extract-traits-from-floras-my/scripts/flora_qa.R")
# flora_clauses.R defines n(), which must not hide dplyr::n() (#314)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
unit_conversions <- read_csv(
  "config/unit_conversions.csv",
  col_types = cols(.default = "c")
)
root <- tempfile("flora-qa-")
id <- "Test_2026"
dir.create(file.path(root, "data", id, "raw"), recursive = TRUE)
td <- tribble(
  ~taxon_name , ~taxon_rank , ~rank_scored_from , ~trait           , ~trait_value , ~trait_value_clean , ~value_type , ~unit , ~source_id   ,
  # min 2 cm > max 15 mm: flagged after conversion to the trait unit (mm)
  "A a"       , "species"   , NA                , "leaf_length"    , "2"          , "2"                , "minimum"   , "cm"  , NA           ,
  "A a"       , "species"   , NA                , "leaf_length"    , "15"         , "15"               , "maximum"   , "mm"  , NA           ,
  # min 5 mm < max 1 cm: not flagged, though 5 > 1 in the source units
  "A b"       , "species"   , NA                , "leaf_length"    , "5"          , "5"                , "minimum"   , "mm"  , NA           ,
  "A b"       , "species"   , NA                , "leaf_length"    , "1"          , "1"                , "maximum"   , "cm"  , NA           ,
  # 150 cm against 15 mm: more than ten times the other species
  "A c"       , "species"   , NA                , "leaf_length"    , "150"        , "150"              , "maximum"   , "cm"  , NA           ,
  # categorical: the build value is the source term
  "A b"       , "species"   , "genus"           , "leaf_shape"     , "oblong"     , "oblong"           , "mode"      , NA    , "Other_1999" ,
  "A"         , "genus"     , NA                , "flowering_time" , "March"      , "nnynnnnnnnnn"     , "mode"      , NA    , NA           ,
  # unmapped: stays in trait_data.csv only
  "A b"       , "species"   , NA                , NA               , NA           , NA                 , "mode"      , NA    , NA
) |>
  mutate(
    commonness_qualifier = NA,
    population_region = NA,
    form = NA,
    entity_measured = NA,
    trait_value_raw = "x",
    entity_type = taxon_rank,
    in_traits.yml = if_else(is.na(trait), NA, "x"),
    source_section = "Description, p. 1",
    pdf_page = "1",
    printed_page = "1",
    notes = if_else(is.na(trait), "UNMAPPED: leaf | description", NA)
  )
write_csv(td, file.path(root, "data", id, "raw", "trait_data.csv"), na = "")
withr::with_dir(root, {
  # flora_qa() prints every table; keep the test output short
  sink(nullfile())
  out <- flora_qa(
    id,
    traits = traits,
    unit_conversions = unit_conversions,
    dict = list()
  )
  sink()
  dd <- flora_make_data(id, traits = traits)
  written <- read_csv(
    file.path("data", id, "data.csv"),
    col_types = cols(.default = "c"),
    na = ""
  )
})
unlink(root, recursive = TRUE)
stopifnot(
  identical(out$min_gt_max$taxon_name, "A a"),
  identical(out$sizes_far_above_genus$taxon_name, "A c"),
  nrow(written) == 7,
  !anyNA(written$trait),
  identical(
    written$value,
    c("2", "15", "5", "1", "150", "oblong", "nnynnnnnnnnn")
  ),
  identical(
    written$trait_scoring_method,
    c(rep("inferred_from_species", 5), rep("inferred_from_genus", 2))
  ),
  identical(written$source_id, c(rep(id, 5), "Other_1999", id))
)
# dictionary terms left in unmapped description clauses, for unscored traits only
hits <- flora_dictionary_hits(
  tribble(
    ~trait       , ~trait_value_raw   , ~source_section     , ~notes                               ,
    NA           , "anthers introrse" , "Description, p. 1" , "UNMAPPED: anthers | description"    ,
    NA           , "leaves ovate"     , "Description, p. 1" , "UNMAPPED: leaves | shape"           ,
    NA           , "anthers extrorse" , "Ecology, p. 1"     , "UNMAPPED: section | text | ecology" ,
    "leaf_shape" , "leaves elliptic"  , "Description, p. 1" , NA
  ),
  dict = list(
    leaf_shape = c("\\bovate\\b" = "ovate"),
    flower_anther_orientation = c(
      "introrse" = "introrse",
      "extrorse" = "extrorse"
    )
  )
)
stopifnot(
  identical(hits$trait, "flower_anther_orientation"),
  identical(hits$example, "anthers introrse"),
  identical(hits$organs, "anthers")
)
cat("ok\n")
# the shell entry passes on a committed dataset; needs no PDF
rscript <- file.path(R.home("bin"), "Rscript")
entry <- file.path(
  ".github/skills/extract-traits-from-floras-my/scripts",
  "flora_qa.R"
)
run <- \(...) {
  suppressWarnings(system2(
    rscript,
    c(entry, ...),
    stdout = FALSE,
    stderr = FALSE
  ))
}
stopifnot(run("Jones_1995") == 0, run() != 0)
