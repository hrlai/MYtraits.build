# Latiff_1996: Nyctaginaceae, Tree Flora of Sabah and Sarawak vol. 2,
# pp. 251-255.
#
# Input:   the clauses typed below from the text layer of Nyctaginaceae.pdf
#          (inst/extdata/myflora/TFSS/); raw/section_text.csv (Distribution,
#          Ecology, ... paragraphs and key annotations, verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Latiff_1996/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Latiff_1996"
page_offset <- 244L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- descriptions ------------------------------------------------------------
lobes_note <- "Perianth lobes counted."
lobes <- function(x, ...) {
  n("flower_perianth_merism", x, note = lobes_note, ...)
}
perianth_length <- function(x) v("flower_length", x, em = "perianth")
defence <- function(...) k("plant_physical_defence_structures", ...)
perianth_text <- "perianth | description"
stigma <- "stigma | shape"
exserted <- "stamens | arrangement | exserted"
seed_inside <- "seeds | description | embryo, endosperm"
bracteoles <- "bracteoles | description"
fruit_glands <- "fruit | glands | rows of viscid glands or prickles"
infl_shape <- "inflorescence | branching"

family <- taxon(
  "Nyctaginaceae",
  "family",
  P(251),
  C(
    "Trees, shrubs, herbs, or climbers",
    k("plant_growth_form")
  ),
  C("wood (in Pisonia) with included phloem", "wood | description"),
  C(
    "Leaves opposite, alternate or rarely in whorls",
    k(
      "leaf_phyllotaxis",
      "opposite alternate",
      "opposite alternate",
      q = "usually"
    ),
    k("leaf_phyllotaxis", "whorls", "whorled", q = "rarely")
  ),
  C("simple", k("leaf_compoundness")),
  C("without stipules", k("leaf_stipule_presence")),
  C(
    "Inflorescences cymose, often thyrsoid, corymbose or umbellate",
    k("inflorescence_type", "cymose", "cyme"),
    k(
      "inflorescence_type",
      "thyrsoid corymbose umbellate",
      "panicle corymb umbel",
      q = "often"
    )
  ),
  C(
    "terminal, axillary or sometimes borne on the stems",
    k("inflorescence_type", "terminal axillary", "terminal axillary"),
    "inflorescence | arrangement | borne on the stems"
  ),
  C("bracts and bracteoles present", "bracts | presence"),
  C("Flowers radially symmetrical", k("flower_perianth_symmetry")),
  C("bisexual or unisexual", k("flower_structural_sex_type")),
  C("pedicellate, sometimes enclosed by bracts", "pedicel | presence"),
  C(
    "the bracts often brightly coloured or resembling perianth lobes",
    "bracts | colour"
  ),
  C(
    "perianth tubular, bell-shaped, funnel-shaped or urceolate",
    k("flower_shape")
  ),
  C("shortly 5--10-lobed", lobes("5--10")),
  C(
    "sometimes adnate to the pedicel, the basal part persistent, enclosing the receptacle, clavate or funnel-shaped, the apices partly plaited or valvate in bud, green or variously coloured",
    perianth_text,
    "perianth | colour | green or variously coloured"
  ),
  C(
    "stamens 1--40, in 1--2 whorls",
    n("flower_fertile_stamens_count", "1--40"),
    n("flower_androecium_structural_whorls_count", "1--2")
  ),
  C(
    "connate at base, free from the perianth",
    filament_fusion("connate", "connate")
  ),
  C("anthers 2-locular", "anthers | count | thecae"),
  C(
    "latrorse, basifixed",
    k("flower_anther_orientation"),
    k("flower_anther_attachment")
  ),
  C("ovary subsessile, superior", k("flower_ovary_position")),
  C("1-locular", n("flower_structural_carpels_count", "1")),
  C("ovule anatropous", "ovules | description"),
  C(
    "style terminal, stigma capitate or frilled to shortly lobed",
    "style | arrangement",
    stigma
  ),
  C("Fruits indehiscent", k("fruit_dehiscence")),
  C(
    "enclosed by basal persistent part of the perianth lobes",
    "fruit | description | enclosed in the perianth (question 2)"
  ),
  C(
    "smooth, or with viscid ribs and glands, sometimes the glands accrescent into prickles",
    k("fruit_surface_texture", "smooth ribs", "smooth ribbed"),
    fruit_glands
  ),
  C("pericarp thin", "fruit | texture | pericarp"),
  C("Seeds 1 per fruit", n("seeds_per_fruit", "1")),
  C("embryo straight or folded; endosperm abundant", seed_inside)
)

pisonia <- taxon(
  "Pisonia",
  "genus",
  P(252),
  C(
    "Trees to 30 m tall, unarmed, or thorny climbers (P. aculeata)",
    k("plant_growth_form"),
    v("plant_height", "to 30 m"),
    defence("unarmed thorny", "absent thorn")
  ),
  C("Branches sympodial", "twigs | branching"),
  C(
    "Bark soft and spongy, brittle, pale cream",
    "bark | texture",
    "bark | colour | cream has no level"
  ),
  C("Leaves opposite", k("leaf_phyllotaxis")),
  C("entire", k("leaf_margin")),
  C("dull", k("leaf_surface_reflectivity", "dull", "dull")),
  C("drying chartaceous and black to dark brown", "leaf | description | dried"),
  P(253),
  C("midrib flat above", "midrib | shape"),
  C(
    "Inflorescences axillary or terminal cymes (rarely borne on leafless stems or branches)",
    k(
      "inflorescence_type",
      "axillary terminal cymes",
      "axillary terminal cyme",
      q = "usually"
    ),
    "inflorescence | arrangement | on leafless stems"
  ),
  C(
    "2--8-times umbellately branched, each ultimate branch bearing 1--3 flowers",
    infl_shape
  ),
  C("pedicels with 1--3, small, caducous bracteoles", bracteoles),
  C("Flowers bisexual or unisexual", k("flower_structural_sex_type")),
  C("greenish white", k("flower_colour", "white", "white_cream")),
  C("perianths fleshy, valvate in bud", perianth_text),
  C("bell-shaped, tubular, urceolate, or funnel-shaped", k("flower_shape")),
  C(
    "5- or rarely 10-lobed",
    lobes("5", q = "usually"),
    lobes("10", q = "rarely")
  ),
  C(
    "basal part tubular, coriaceous, persistent, accrescent and elongating after anthesis, apical part coloured, often circumscissile",
    perianth_text
  ),
  C(
    "stamens 2--40, in 1--2 whorls, mostly exserted and sterile",
    n("flower_androecium_structural_whorls_count", "1--2"),
    "stamens | count | 'mostly ... sterile': fertile number not stated",
    exserted
  ),
  C(
    "ovary, elongated, smooth, style longer than the ovary",
    "ovary | shape",
    "style | size"
  ),
  C("stigma capitate, lobes frilled, radiating or unilateral", stigma),
  C(
    "Fruits coriaceous",
    k("fruit_constitution")
  ),
  C(
    "often crowned by a perianth limb",
    "fruit | description | crowned by the perianth"
  ),
  C(
    "smooth or with 5 ribs",
    k("fruit_surface_texture", "smooth ribs", "smooth ribbed")
  ),
  C(
    "viscid due to the presence of longitudinal rows of glands, which sometimes developing into prickles; sometimes a rostrum also developed",
    fruit_glands
  ),
  C("Seeds oblong", "seeds | shape | oblong has no level"),
  C(
    "embryo straight, deeply longitudinally furrowed; cotyledons recurved and surrounding the perisperm, the latter sometimes reduced to a gelatinous mass",
    seed_inside
  )
)

p_aculeata <- taxon(
  "Pisonia aculeata",
  "species",
  region = region,
  P(253),
  S("Description in key"),
  C(
    "Scandent climber c. 20 m high, with mostly recurved thorns",
    k("plant_growth_form"),
    v("plant_height_climbing_plant", "c. 20 m"),
    defence("thorns", "thorn"),
    "thorns | shape | recurved"
  ),
  C(
    "Leaves elliptic 4--10 x 1.2--5 cm",
    k("leaf_shape"),
    lw("leaf", "4--10 x 1.2--5 cm")
  ),
  C("Flowers unisexual", k("flower_structural_sex_type")),
  C("in dense, axillary cymes", k("inflorescence_type")),
  C(
    "Fruits clavate, c. 15 x 2 mm, sericeous",
    k("fruit_shape"),
    lw("fruit", "c. 15 x 2 mm"),
    k("fruit_surface_hairs", "sericeous", "hairy")
  ),
  # the key line adds what the description lacks (#408)
  S("Key to Pisonia species (lead)"),
  C(
    "Perianth limb with 5 large lobes, alternating with 5 smaller ones",
    "perianth lobes | description"
  ),
  C(
    "Fruit 5-ribbed, each rib with a row of biseriate glandular appendages",
    k("fruit_surface_texture", "ribbed", "ribbed"),
    "fruit | description | glands on the ribs"
  )
)

p_grandis <- taxon(
  "Pisonia grandis",
  "species",
  region = region,
  P(253),
  C(
    "Shrub or tree to 30 m high, c. 100 cm diameter, usually much smaller",
    k("plant_growth_form"),
    v("plant_height", "to 30 m"),
    v("stem_diameter", "c. 100 cm")
  ),
  C("with large exposed roots", "roots | description"),
  P(255),
  C("wood soft and light", "wood | texture"),
  C(
    "Twigs light-coloured, when dry with conspicuous furrows and large leaf scars",
    "twigs | colour",
    "twigs | surface | dried"
  ),
  C(
    "Leaves membranous; elliptic, oblong or ovate, 10--20 x 6--10 cm",
    k("leaf_constitution"),
    k("leaf_shape"),
    lw("leaf", "10--20 x 6--10 cm")
  ),
  C(
    "base cuneate, rounded or cordate, mostly asymmetric",
    k("leaf_base_shape", "cuneate rounded cordate", "cuneate rounded cordate"),
    k("leaf_base_shape", "asymmetric", "oblique", q = "mostly")
  ),
  C("apex acuminate", k("leaf_apex_shape")),
  C("with red or dark coloured veins", "lateral veins | colour"),
  C(
    "sericeous, early glabrescent, tardily so on the veins beneath",
    "leaf | indumentum | glabrescent"
  ),
  C("petioles 1--6 cm long", v("petiole_length", "1--6 cm")),
  C(
    "Inflorescence a terminal, cymose, 1.7--3.5 x 3--4.5 cm",
    k("inflorescence_type"),
    v("inflorescence_length", "1.7--3.5 cm"),
    v("inflorescence_diameter", "3--4.5 cm")
  ),
  C(
    "peduncles c. 1.5 cm long, light-brown hairy",
    v("inflorescence_peduncle_length", "c. 1.5 cm"),
    "peduncle | indumentum"
  ),
  C("pedicels 1--2.5 mm long", v("pedicel_length", "1--2.5 mm")),
  C("at the upper or lower part with 2--4 oblong bracteoles", bracteoles),
  C("Flowers bisexual", k("flower_structural_sex_type")),
  C(
    "perianth white, funnel-shaped, c. 4 mm long, 5-lobed",
    k("flower_colour"),
    k("flower_shape"),
    perianth_length("c. 4 mm"),
    lobes("5")
  ),
  C("limbs with 5 rows of black glands", "perianth | glands"),
  C(
    "stamens 6--10, exserted for 2 mm long",
    n("flower_fertile_stamens_count", "6--10"),
    exserted
  ),
  C("stigma frilled, not exserted", stigma),
  C(
    "Fruits cylindrical to clavate, c. 12 x 2.5 mm",
    k("fruit_shape"),
    lw("fruit", "c. 12 x 2.5 mm")
  ),
  C(
    "with 5 ribs, each bearing a row of viscid uniseriate prickles of c. 1 mm long, hairy between the ribs",
    k("fruit_surface_texture", "ribs prickles", "ribbed spiny"),
    k("fruit_surface_hairs", "hairy", "hairy"),
    fruit_glands
  ),
  C("stalks 1--1.5 cm long", "fruit stalk | size"),
  C("Seeds 9--10 x 1.5--2 mm", lw("seed", "9--10 x 1.5--2 mm"))
)

p_umbellifera <- taxon(
  "Pisonia umbellifera",
  "species",
  region = region,
  P(255),
  C(
    "Shrub or tree to 28 m high, unarmed",
    k("plant_growth_form"),
    v("plant_height", "to 28 m"),
    defence("unarmed", "absent")
  ),
  C("Bark smooth, greyish", k("bark_texture"), k("bark_colour")),
  C(
    "inner bark pale green; sapwood soft, cream",
    "inner bark | colour",
    "sapwood | colour"
  ),
  C(
    "Leaves sometimes crowded at the ends of twigs",
    k("leaf_arrangement", "crowded", "crowded", q = "sometimes")
  ),
  C(
    "glabrous beneath",
    k("leaf_hairs_adult_leaves", "glabrous", "glabrous", em = "lower surface")
  ),
  C(
    "ovate to elliptic-oblong, 9--23 x 4--11 cm",
    k("leaf_shape"),
    lw("leaf", "9--23 x 4--11 cm")
  ),
  C("base cuneate to rounded", k("leaf_base_shape")),
  C("apex acute to rounded", k("leaf_apex_shape")),
  C("without contrasting dark veins", "lateral veins | colour"),
  C("petioles 0.5--4 cm long", v("petiole_length", "0.5--4 cm")),
  C(
    "Inflorescence a terminal, branched, many-flowered compound umbel",
    k("inflorescence_type"),
    infl_shape
  ),
  C(
    "3--9 cm across, sericeous or glabrous",
    v("inflorescence_diameter", "3--9 cm"),
    "inflorescence | indumentum"
  ),
  C(
    "peduncles 3.5--6 mm long",
    v("inflorescence_peduncle_length", "3.5--6 mm")
  ),
  C("pedicels 1.5--6 mm long", v("pedicel_length", "1.5--6 mm")),
  C("with 1--3 small bracteoles at the base or higher", bracteoles),
  C(
    "Flowers bisexual or unisexual, yellow",
    k("flower_structural_sex_type"),
    k("flower_colour")
  ),
  C(
    "perianth 2.5--7 mm long, bell-shaped",
    perianth_length("2.5--7 mm"),
    k("flower_shape")
  ),
  C("limbs with short brown hairs", "perianth | indumentum"),
  C(
    "stamens 6--14, exserted to 4 mm",
    n("flower_fertile_stamens_count", "6--14"),
    exserted
  ),
  C(
    "stigma frilled, exserted for c. 1 mm in unisexual flowers and c. 1.5 mm in bisexual flowers",
    stigma
  ),
  C(
    "Fruits cylindrical, black, 2--4 x 0.3 cm",
    k("fruit_shape"),
    k(
      "fruit_colour",
      "black",
      "black",
      note = "Only colour printed; ripeness not stated."
    ),
    lw("fruit", "2--4 x 0.3 cm")
  ),
  C(
    "5-ribbed, each rib with a row of viscid glands",
    k("fruit_surface_texture", "ribbed", "ribbed"),
    fruit_glands
  ),
  C("stalks 0.7--1.5 cm long", "fruit stalk | size"),
  C("Seeds 17--20 x 2 mm", lw("seed", "17--20 x 2 mm"))
)

# Introduced genera described only in the key to genera: growth form, and the
# spines of Bougainvillea (#333). The full annotation is in
# raw/section_text.csv.
boerhavia <- taxon(
  "Boerhavia",
  "genus",
  P(252),
  S("Description in key"),
  C("Annual herbs", k("plant_growth_form"))
)
mirabilis <- taxon(
  "Mirabilis",
  "genus",
  P(252),
  S("Description in key"),
  C("Erect herb, c. 60 cm tall", k("plant_growth_form"))
)
bougainvillea <- taxon(
  "Bougainvillea",
  "genus",
  P(252),
  S("Description in key"),
  C(
    "Coarse climbers with supra-axillary spines",
    k("plant_growth_form"),
    defence("spines", "spine")
  )
)

own <- bind_rows(
  family,
  boerhavia,
  mirabilis,
  bougainvillea,
  pisonia,
  p_aculeata,
  p_grandis,
  p_umbellifera
)
introduced <- c("Boerhavia", "Mirabilis", "Bougainvillea")
flags <- distinct(own, block, rank) |>
  mutate(
    status = if_else(block %in% introduced, "key annotation", "accepted"),
    flag = case_when(
      block %in% introduced ~
        "Introduced, described only in the key: growth form (and spines) scored, the rest kept unmapped (#333).",
      block == "Pisonia aculeata" ~
        "Native, described only in the key to species: scored like the other species."
    )
  )

# ---- section paragraphs, copy-down, output -----------------------------------
sections <- read_csv(
  file.path(raw_dir, "section_text.csv"),
  col_types = "ccic"
) |>
  transmute(
    block = taxon_name,
    population_region = if_else(
      flags$rank[match(block, flags$block)] == "species",
      region,
      NA_character_
    ),
    trait_value_raw = text,
    value_type = "mode",
    source_section,
    printed_page,
    notes = flora_unmapped_note("section", "text", str_to_lower(source_section))
  )
stopifnot(all(sections$block %in% flags$block))

members <- flags |>
  filter(rank == "species", status == "accepted") |>
  transmute(block, rank, genus = word(block, 1), group = NA, species = block)
with_pages <- mutate(own, pdf_page = printed_page - page_offset)
copied <- flora_copy_down(
  filter(with_pages, rank != "species"),
  filter(with_pages, block %in% members$block),
  members
)
message("Not copied down:")
print(attr(copied, "rejected"), n = 50)

out <- bind_rows(own, sections, copied) |>
  transmute(
    taxon_name = block,
    taxon_rank = flags$rank[match(block, flags$block)],
    entity_type = "species",
    rank_scored_from,
    commonness_qualifier = cq,
    population_region,
    form = NA_character_,
    entity_measured,
    trait,
    trait_value_raw,
    trait_value,
    trait_value_clean,
    value_type,
    unit,
    source_section,
    pdf_page = printed_page - page_offset,
    printed_page,
    notes,
    source_id
  ) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  arrange(match(taxon_name, flags$block), printed_page) |>
  flora_finalise(traits)
write_csv(out, file.path(raw_dir, "trait_data.csv"), na = "")
write_csv(
  flora_unmapped_summary(out),
  file.path(raw_dir, "unmapped_terms.csv"),
  na = ""
)
flags |>
  mutate(
    n_mapped_rows = map_int(block, \(b) {
      sum(out$taxon_name == b & !is.na(out$trait))
    })
  ) |>
  select(taxon_name = block, taxon_rank = rank, status, n_mapped_rows, flag) |>
  write_csv(file.path(raw_dir, "taxon_flags.csv"), na = "")
