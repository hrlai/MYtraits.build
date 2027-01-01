# Pearce_2004: Symplocaceae, Tree Flora of Sabah and Sarawak vol. 5,
# pp. 389-431.
#
# Input:   the clauses typed below from the text layer of Symplocaceae.pdf
#          (inst/extdata/myflora/pdf/TFSS/, 2008 electronic version);
#          raw/section_text.csv (Distribution, Ecology, ... paragraphs and the
#          texts on varieties in the keys to varieties, verbatim).
# Outputs: raw/trait_data.csv, raw/unmapped_terms.csv, raw/taxon_flags.csv
# Run:     uvr run data/Pearce_2004/raw/build_trait_data.R

source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_assemble.R"
)
source(".github/skills/extract-traits-from-floras-my/scripts/flora_clauses.R")
id <- "Pearce_2004"
page_offset <- 382L # printed page minus pdf page
region <- "Sabah and Sarawak"
raw_dir <- file.path("data", id, "raw")
traits <- yaml::read_yaml("config/traits.yml")$traits$elements
dict <- flora_load_dict(
  ".github/skills/extract-traits-from-floras-my/assets/flora_dictionary.csv"
)

# ---- scorers used for many species -------------------------------------------
# Read from the clause with the dictionary.
habit <- k("plant_growth_form")
bark_surface <- k("bark_texture")
bark_colour <- k("bark_colour")
arranged <- k("leaf_arrangement")
alternate <- k("leaf_phyllotaxis", "alternate", "alternate")
texture <- k("leaf_constitution")
glossy <- k("leaf_surface_reflectivity", em = "upper surface")
shape <- k("leaf_shape")
base <- k("leaf_base_shape")
margin <- k("leaf_margin")
posture <- k("leaf_margin_posture")
apex <- k("leaf_apex_shape")
inflorescence <- k("inflorescence_type")
fragrant <- k("flower_scent_production")
flower_colour <- k("flower_colour")
fruit_shape <- k("fruit_shape")
ridged <- k("fruit_surface_texture")
fruit_colour <- k("fruit_colour")

height <- function(x) v("plant_height", x)
trunk <- function(x) v("stem_diameter", x)
blade <- function(x) list(shape, lw("leaf", x))
petiole <- function(x) v("petiole_length", x)
pedicel <- function(x) v("pedicel_length", x)
infl_length <- function(x) v("inflorescence_length", x)
axis_length <- function(x) {
  v("inflorescence_length", x, em = "inflorescence axis")
}
flowers <- function(x, q = NULL) n("flowers_per_inflorescence", x, q = q)
bract <- function(x, em = "bract") v("flower_bract_length", x, em = em)
bracteole <- function(x) v("flower_bracteole_length", x)
calyx_lobe <- function(x) v("flower_sepal_length", x, em = "calyx lobe")
corolla <- function(x) v("flower_length", x, em = "corolla")
corolla_lobe <- function(x) {
  v("flower_corolla_lobe_length", x, em = "corolla lobe")
}
# A corolla divided almost to the base: its printed shape is that of its lobes.
lobe_shape <- function(term, clean = term, note = NA) {
  k("flower_petal_shape", term, clean, em = "corolla lobe", note = note)
}
corolla_shape <- function(term) {
  lobe_shape(
    term,
    note = "Printed for the corolla, which is divided almost to its base."
  )
}
stamens <- function(x) n("flower_fertile_stamens_count", x)
stamen_tube <- filament_fusion("joined", "connate")
anthers_yellow <- k("flower_anther_colour", "yellow", "yellow")
ovary <- function(x) {
  v(
    "flower_ovary_length",
    x,
    note = "Height of the inferior ovary scored as its length (question 2)."
  )
}
style <- function(x) v("flower_style_length", x)
fruit <- function(x) lw("fruit", x)

hairs <- function(trait, term, clean = "hairy", em = NA, note = NA) {
  k(trait, term, clean, em = em, note = note)
}
leaf_glabrous <- hairs("leaf_hairs_adult_leaves", "glabrous", "glabrous")
leaf_hairy <- function(term, note = NA) {
  hairs("leaf_hairs_adult_leaves", term, note = note)
}
leaf_both <- function(term) {
  hairs("leaf_hairs_adult_leaves", term, "glabrous hairy")
}
on_midrib <- "Hairs stated on the midrib."
on_veins <- "Hairs stated on the midrib and veins."
young <- "young twigs"
older <- "older twigs"
twigs_glabrous <- hairs("stem_hairs", "glabrous", "glabrous")
twigs_hairy <- function(term, em = NA) hairs("stem_hairs", term, em = em)
terete <- function(em = "twigs") k("stem_shape", "terete", "terete", em = em)
angular <- k("stem_shape", "angular", "angular", em = young)
fruit_glabrous <- hairs("fruit_surface_hairs", "glabrous", "glabrous")
fruit_hairy <- function(term) hairs("fruit_surface_hairs", term)
ripe <- function(term, clean = term) k("fruit_colour", term, clean)

vein <- k(
  "leaf_intramarginal_vein",
  "intramarginal_vein",
  "intramarginal_vein_present"
)
vein_remote <- function(term) {
  list(
    vein,
    k("leaf_intramarginal_vein_position", term, "remote_from_margin")
  )
}

# ---- clauses kept unmapped ---------------------------------------------------
inner_bark <- "inner bark | colour"
bark_other <- "bark | description"
sapwood <- "sapwood | colour"
twig_size <- "twigs | size | diameter"
twig_form <- "twigs | shape"
twig_surface <- "twigs | surface"
twig_colour <- "twigs | colour"
twig_glabrescent <- "twigs | indumentum | glabrescent"
buds <- "terminal bud | description"
leaf_glabrescent <- "leaf | indumentum | glabrescent"
dried <- "leaf | colour | dried"
acumen <- "acumen | size"
midrib <- "midrib | surface"
side_veins <- "lateral veins | count"
side_vein_course <- "lateral veins | description"
net_veins <- "intercostal venation | description"
petiole_form <- "petiole | shape"
petiole_hairs <- "petiole | indumentum"
petiole_other <- "petiole | description"
infl_form <- "inflorescence | description"
axis_hairs <- "inflorescence axis | indumentum"
bract_form <- "bracts | description"
bract_hairs <- "bracts | indumentum"
bract_kept <- "bracts | persistence"
bracteole_form <- "bracteoles | description"
pedicel_form <- "pedicel | presence"
calyx_size <- "calyx | size"
calyx_form <- "calyx | description"
corolla_hairs <- "corolla | indumentum"
disk <- "disk | description"
ovary_hairs <- "ovary | indumentum"
style_hairs <- "style | indumentum"
infr <- "infructescence | description"
fruit_calyx <- "fruit | description | calyx remains"
fruit_form <- "fruit | description"
text <- "section | text | distribution and ecology"

# ---- descriptions ------------------------------------------------------------
symplocos <- taxon(
  "Symplocos",
  "genus",
  P(389),
  C(
    "Shrubs or trees to 35 m tall, 60 cm diameter",
    habit,
    height("to 35 m"),
    trunk("to 60 cm")
  ),
  C("Leaves alternate or spiral", alternate, arranged),
  C("simple, pinnately veined", k("leaf_compoundness"), "leaf | venation"),
  C(
    "often toothed",
    k("leaf_margin", "toothed", "toothed", q = "often")
  ),
  C("often drying discolourous or yellow-tinged", dried),
  C(
    "Stipules absent",
    k("leaf_stipule_presence", "absent", "stipule_absent")
  ),
  C(
    "Inflorescences spicate, racemose or paniculate, rarely flowers solitary, mostly in the axils of upper leaves, sometimes condensed into clusters, sometimes terminal or in the axils of fallen leaves",
    inflorescence,
    infl_form
  ),
  C(
    "Flowers subtended by a bract and 2 bracteoles (rarely several bracts and bracteoles by abortion of flowers)",
    "bracts | count"
  ),
  C(
    "bisexual, radially symmetrical",
    k("flower_structural_sex_type", "bisexual", "bisexual"),
    k("flower_perianth_symmetry")
  ),
  C(
    "those on a single flowering shoot opening almost simultaneously",
    "flower | flowering | synchrony"
  ),
  C(
    "sometimes fragrant",
    k(
      "flower_scent_production",
      "fragrant",
      "scent_produced",
      q = "sometimes"
    )
  ),
  C(
    "calyx tube very short, lobes 3--5, imbricate, persistent",
    "calyx lobes | count",
    calyx_form
  ),
  C(
    "corolla sympetalous, 3--5-lobed but divided almost to the base in the subgen. Hopea",
    k("flower_petal_fusion"),
    n("flower_perianth_merism", "3--5")
  ),
  C(
    "lobes quincuncially imbricate, white, bluish or purplish",
    flower_colour,
    "corolla lobes | arrangement"
  ),
  C("stamens 4 to numerous", stamens("4 to numerous")),
  P(390),
  C(
    "either connate into a long monadelphous tube (in subgen. Symplocos) or only connate at the very base into monadelphous or into pentadelphous (with the bundles alternate with the petals) tube (in subgen. Hopea)",
    filament_fusion("connate", "connate"),
    "stamens | arrangement"
  ),
  C("inserted on the base of the corolla", "stamens | insertion"),
  C(
    "anthers globose, 2-loculed, lengthwise dehiscent, introrse",
    k("flower_anther_dehiscence"),
    k("flower_anther_orientation"),
    "anther | shape"
  ),
  C(
    "ovary inferior to slightly semi-inferior",
    k(
      "flower_ovary_position",
      "inferior semi-inferior",
      "inferior half_inferior"
    )
  ),
  C("2--5-loculed", n("flower_structural_carpels_count", "2--5")),
  C(
    "ovules 2--4 in each locule, pendulous, anatropous-epitropous or amphitropous, unitegmic, tenuicellular",
    n("flower_ovules_per_functional_carpel_count", "2--4"),
    "ovule | description"
  ),
  C(
    "style 1, stigma punctiform or peltate",
    "style | count",
    "stigma | shape"
  ),
  C(
    "Fruit a monopyrenous drupe crowned by the persistent calyx lobes",
    k("fruit_type", "drupe", "drupe"),
    fruit_calyx
  ),
  C(
    "cylindrical to globose, flask-shaped or spindle-shaped",
    k(
      "fruit_shape",
      "cylindrical globose spindle-shaped",
      "cylindrical globoid fusiform"
    ),
    "fruit | shape | flask-shaped"
  ),
  C(
    "in many species epicarp blue to deep violet, sometimes black",
    "fruit | colour | in many species"
  ),
  C(
    "mesocarp usually thin, sometimes thick and then often quite hard",
    "mesocarp | description"
  ),
  C(
    "stone sculptured or longitudinally ridged, occasionally smooth",
    "stone | surface"
  ),
  C(
    "Seeds straight or curved, one in each developed locule",
    "seed | description"
  ),
  C(
    "embryo straight or curved, cotyledons short, linear; endosperm copious",
    "embryo | description"
  ),
  S("Ecology"),
  C(
    "various insects including bees and bumble bees have been reported as visiting flowers",
    k(
      "flower_visitor",
      "insects bees bumble_bees",
      "insect bee bumblebee",
      note = "From the Ecology paragraph of the genus; no place stated."
    )
  )
)

adenophylla <- taxon(
  "Symplocos adenophylla",
  "species",
  region = region,
  P(397),
  C(
    "Shrub or tree, 15--30 m tall, 20--40 cm diameter",
    habit,
    height("15--30 m"),
    trunk("20--40 cm")
  ),
  C(
    "Bark smooth, often mottled, pale grey to dark brown or black",
    bark_surface,
    bark_colour
  ),
  C("inner bark pale yellow, brown, pink or green", inner_bark),
  C("Sapwood yellow to brown, medium hard", sapwood),
  C(
    "Twigs straight, terete, (2--)3--4(--4.5) mm diameter",
    terete(),
    twig_size,
    twig_form
  ),
  C(
    "young parts finely striate, densely minutely rufous to dark brown tomentose, grey to red-brown",
    twigs_hairy("tomentose", em = young),
    twig_surface,
    twig_colour
  ),
  C(
    "older parts almost smooth, glabrescent, dark grey to black",
    twig_surface,
    twig_glabrescent,
    twig_colour
  ),
  C("Leaves spirally arranged", arranged),
  C("thin-coriaceous, slightly glossy above", texture, glossy),
  C(
    "sparsely puberulous to glabrous on both surfaces",
    hairs(
      "leaf_hairs_adult_leaves",
      "puberulous glabrous",
      "hairy glabrous"
    )
  ),
  C("drying pale olive-green to rich chocolate-brown", dried),
  C(
    "blade ovate-elliptic, (4--)5--10(--15.5) x (0.7--)1.5--3(--5.5) cm",
    blade("(4--)5--10(--15.5) x (0.7--)1.5--3(--5.5) cm")
  ),
  C("base slightly asymmetric, shortly attenuate", base),
  C(
    "margin slightly recurved, usually appearing very shallowly toothed or crenulate from base to apex due to the presence of densely set but hardly raised pellucid glands",
    posture,
    "leaf margin | description | toothed only in appearance, by glands"
  ),
  P(398),
  C(
    "apex attenuate, acumen curved, to 3 cm long",
    "leaf apex | shape",
    acumen
  ),
  C("midrib finely channelled above, sharp below", midrib),
  C(
    "lateral veins (5--)6--7(--11) pairs, obscure above, distinct below, distant",
    side_veins,
    side_vein_course
  ),
  C("looping and joining to form an intramarginal vein", vein),
  C("intercostal venation finely reticulate, distinct below", net_veins),
  C(
    "petiole (4--)6--9(--11) mm long, shallowly channelled almost to the base above",
    petiole("(4--)6--9(--11) mm"),
    petiole_form
  ),
  C(
    "flanges glandular as the leaf margin at least near junction with the blade",
    petiole_other
  ),
  C(
    "glabrous or if pubescent the indumentum as that of the twig",
    petiole_hairs
  ),
  C(
    "slender, rugulose, usually drying same colour as twig",
    k("petiole_shape", "slender", "slender"),
    petiole_other
  ),
  C(
    "Inflorescences racemes or panicles with up to 3 basal branches, 0.9--4(--6) cm long, many-flowered",
    inflorescence,
    infl_length("0.9--4(--6) cm"),
    infl_form
  ),
  C(
    "axis indument as twig, bracts, bracteoles and ovary",
    axis_hairs
  ),
  C(
    "bracts and bracteoles with pellucid glands on margin, persistent in fruit, minute, to 1.2 mm and 0.5--0.8 mm long respectively",
    bract("to 1.2 mm"),
    bracteole("0.5--0.8 mm"),
    bract_form,
    bract_kept
  ),
  C(
    "Flowers: upper ones sessile, lower ones sometimes shortly pedicellate (pedicels to 2.5 mm long), minute",
    pedicel("to 2.5 mm"),
    pedicel_form
  ),
  C(
    "calyx lobes triangular with rounded apex, more or less densely rufous or dark brown puberulent-tomentose but less densely so towards the sometimes pellucid-glandular margin, 0.3--0.7 mm long",
    calyx_lobe("0.3--0.7 mm"),
    calyx_form
  ),
  C(
    "corolla lobes oblong-ovate, white to yellow when fresh, fragrant, glabrous, to 3 mm long",
    lobe_shape("oblong ovate"),
    flower_colour,
    fragrant,
    corolla_lobe("to 3 mm"),
    corolla_hairs
  ),
  C(
    "stamens 25 or more, anthers yellow when fresh",
    stamens("25 or more"),
    anthers_yellow
  ),
  C("disk glabrous", disk),
  C("style glabrous, to 2 mm long", style("to 2 mm"), style_hairs),
  C("Infructescences often with rather few fruits", infr),
  C(
    "Fruits cylindrical-ellipsoid to slightly obovoid, to 1 x 0.6 cm, obscurely ridged",
    fruit_shape,
    fruit("to 1 x 0.6 cm"),
    ridged
  ),
  C(
    "sparsely puberulent to glabrous, ripening blue",
    hairs("fruit_surface_hairs", "puberulent glabrous", "hairy glabrous"),
    fruit_colour
  ),
  C(
    "with remains of the calyx lobes incurved over the hardly sunken disk and style-base",
    fruit_calyx
  )
)

anomala <- taxon(
  "Symplocos anomala",
  "species",
  region = region,
  P(399),
  C(
    "Shrub or tree to 30 m tall, to 50 cm diameter",
    habit,
    height("to 30 m"),
    trunk("to 50 cm")
  ),
  C("Bark smooth, grey or brown", bark_surface, bark_colour),
  C("inner bark yellow, pink or brown", inner_bark),
  C("Sapwood yellow to white, hard", sapwood),
  C(
    "Twigs straight, sometimes crooked or slightly zigzag, terete to irregularly grooved, to 5.5 mm diameter, coarsely striate",
    terete(),
    twig_form,
    twig_size,
    twig_surface
  ),
  C(
    "shortly, densely, appressedly pale brown to rufous pilose, pale to dark brown",
    twigs_hairy("pilose"),
    twig_colour
  ),
  C("older parts glabrescent", twig_glabrescent),
  C("Terminal buds densely appressedly pale-brown pilose", buds),
  C("Leaves spirally arranged", arranged),
  C(
    "chartaceous to thin-coriaceous, slightly glossy above",
    texture,
    glossy
  ),
  C("glabrous or virtually so, drying yellow-brown", leaf_glabrous, dried),
  C(
    "blade elliptic to ovate-elliptic, 3.5--10.5 x 1.5--4 cm",
    blade("3.5--10.5 x 1.5--4 cm")
  ),
  C("base shortly attenuate to cuneate", base),
  C("decurrent as flanges on petiole", "leaf base | shape | decurrent"),
  C(
    "margin slightly recurved, obscurely, minutely dark-glandular toothed",
    posture,
    margin
  ),
  C(
    "apex sharply acuminate, acumen slightly curved, to 1.5 cm long",
    apex,
    acumen
  ),
  C(
    "midrib flat or raised above, glabrous or if with hairs, these often located in the channel",
    midrib,
    "midrib | indumentum"
  ),
  C("lateral veins 8--13 pairs", side_veins),
  C(
    "branching and joining towards margins to form an indistinct double intramarginal vein",
    vein
  ),
  C(
    "intercostal venation finely reticulate, forming a loose network below",
    net_veins
  ),
  C(
    "petiole (2--)4.5--6(--7.5) mm long, narrowly flanged to base",
    petiole("(2--)4.5--6(--7.5) mm"),
    petiole_form
  ),
  C(
    "glabrous throughout or shortly pilose along axis above and sparsely pilose below, rugulose, drying same colour as twig or black",
    petiole_hairs,
    petiole_other
  ),
  C(
    "Inflorescences in the axils of upper leaves, racemes to 1.5 cm long, 3--7-flowered",
    inflorescence,
    infl_length("to 1.5 cm"),
    flowers("3--7")
  ),
  C(
    "axis, bracts, bracteoles, calyx and ovary densely, shortly, pale brown appressed-pilose",
    axis_hairs
  ),
  C(
    "bracts and bracteoles persistent, minute",
    bract_kept,
    "bracts | size"
  ),
  C("Flowers: pedicels to c. 2 mm long", pedicel("to c. 2 mm")),
  C(
    "calyx tube to 0.5 mm long, lobes shallow, rounded, ciliolate, to 0.5 mm long",
    calyx_lobe("to 0.5 mm"),
    "calyx tube | size",
    calyx_form
  ),
  C(
    "corolla lobes ovate, white when fresh, glabrous, c. 3 mm long",
    lobe_shape("ovate"),
    flower_colour,
    corolla_lobe("c. 3 mm"),
    corolla_hairs
  ),
  C("stamens 50 or more", stamens("50 or more")),
  C("disk shortly hairy", disk),
  C(
    "ovary c. 0.8 mm high, style glabrous",
    ovary("c. 0.8 mm"),
    style_hairs
  ),
  C("Infructescences to 2.6 cm long", infr),
  C(
    "Fruits 1--3 per infructescence, ellipsoid-obovoid, to 1.5 x 1 cm, faintly ridged or not",
    fruit_shape,
    fruit("to 1.5 x 1 cm"),
    infr,
    "fruit | surface | faintly ridged or not"
  ),
  C(
    "sparsely, shortly pilose to glabrescent",
    "fruit | indumentum | glabrescent"
  ),
  C(
    "ripening purple to black, drying dark brown",
    ripe("purple black")
  ),
  C(
    "with brown to black, persistent, erect to apically incurved calyx lobes and persistent style base",
    fruit_calyx
  )
)

borneensis <- taxon(
  "Symplocos borneensis",
  "species",
  region = region,
  P(399),
  C(
    "Twigs straight, longitudinally grooved, glabrous",
    twigs_glabrous,
    twig_form,
    twig_surface
  ),
  C("Leaves spirally arranged, glabrous", arranged, leaf_glabrous),
  C("drying dark olive-green above, paler below", dried),
  C(
    "blade narrowly elliptic, 5--8 x 2--2.5 cm",
    blade("5--8 x 2--2.5 cm")
  ),
  C("base acute", base),
  C("margin entire, recurved", margin, posture),
  C(
    "apex rounded to slightly acuminate, acumen with a broad, rounded tip",
    k("leaf_apex_shape", "rounded acuminate", "rounded acuminate"),
    "acumen | shape"
  ),
  C("midrib channelled above", midrib),
  C(
    "lateral veins 6--9 pairs, faintly prominent below",
    side_veins,
    side_vein_course
  ),
  C("joining into an intramarginal vein", vein),
  C("intercostal venation reticulate, obscure below", net_veins),
  C("petiole 3--4 mm long", petiole("3--4 mm")),
  C(
    "Inflorescences lax racemes to 5 cm long, 7-- more-flowered",
    inflorescence,
    infl_length("to 5 cm"),
    \(raw) {
      mutate(
        flowers("7 or more")(raw),
        notes = "Printed '7-- more-flowered'; only the minimum is scored."
      )
    }
  ),
  C("axis minutely, sparsely hairy to glabrous", axis_hairs),
  C(
    "bracts and bracteoles caducous, glabrous, ciliolate, c. 1 mm and 0.5 mm long respectively",
    bract("c. 1 mm"),
    bracteole("c. 0.5 mm"),
    bract_kept,
    bract_hairs
  ),
  P(400),
  C("Flowers: pedicels to 2 mm long", pedicel("to 2 mm")),
  C(
    "calyx glabrous, lobes ciliolate, c. 1 mm long",
    calyx_lobe("c. 1 mm"),
    calyx_form
  ),
  C("corolla lobes c. 5 mm long", corolla_lobe("c. 5 mm")),
  C("stamens 60--80", stamens("60--80")),
  C("disk 5-glandular, shortly pilose", disk),
  C(
    "ovary glabrous, 1--1.25 mm high",
    ovary("1--1.25 mm"),
    ovary_hairs
  ),
  C(
    "style c. 5 mm long, glabrous except for the conical, shortly pilose base",
    style("c. 5 mm"),
    style_hairs
  ),
  C("Fruits unknown", "fruit | knowledge | unknown")
)

buxifolia <- taxon(
  "Symplocos buxifolia",
  "species",
  region = region,
  P(400),
  C("Shrub or small tree to 10 m tall", habit, height("to 10 m")),
  C(
    "Twigs straight, stout, to 6 mm diameter, without prominently raised leaf scars",
    twig_form,
    twig_size,
    twig_surface
  ),
  C("young parts longitudinally ridged", twig_surface),
  C(
    "older parts becoming horizontally cracked, glabrous or almost so, dark brown",
    hairs("stem_hairs", "glabrous", "glabrous", em = older),
    twig_surface,
    twig_colour
  ),
  C("Leaves spirally arranged, densely set", arranged, "leaf | spacing"),
  C(
    "coriaceous, glabrous on both surfaces",
    texture,
    leaf_glabrous
  ),
  C(
    "drying olive-brown above, brownish green or yellow-green below",
    dried
  ),
  C(
    "blade obovate-elliptic, 2--4.5 x 1--2.5 cm",
    blade("2--4.5 x 1--2.5 cm")
  ),
  C("base shortly attenuate", base),
  C("decurrent as flanges on petiole", "leaf base | shape | decurrent"),
  C(
    "margin recurved only from midpoint to leaf base, plane and sharply black-gland-tipped denticulate from midpoint to apex",
    margin,
    posture
  ),
  C("apex obtuse to rounded", apex),
  C("midrib narrowly channelled above", midrib),
  C(
    "lateral veins 4--6 pairs, raised or impressed above, prominently raised below, looping and joining at some distance from margin",
    side_veins,
    side_vein_course
  ),
  C(
    "intercostal venation reticulate, raised or obscure above, prominently raised below",
    net_veins
  ),
  C(
    "petiole c. 4(--5) mm long, channelled and sharply flanged to the base, glabrous, eventually rugulose",
    petiole("c. 4(--5) mm"),
    petiole_form,
    petiole_hairs
  ),
  C(
    "Inflorescences in the axils of upper leaves, 1--3-flowered racemes or flowers solitary",
    inflorescence,
    flowers("1--3")
  ),
  C(
    "axis 1.4--3 cm long, glabrous or with sparse, appressed hairs distally",
    axis_length("1.4--3 cm"),
    axis_hairs
  ),
  C(
    "bearing a few to many subfoliose, elliptic, caducous, glabrous, ciliate-margined bracts to 6 x 2 mm",
    lw("flower_bract", "to 6 x 2 mm", em = "bract"),
    bract_form,
    bract_hairs,
    bract_kept
  ),
  C("Flowers: pedicels to 4 mm long", pedicel("to 4 mm")),
  C(
    "calyx divided to base, lobes ovate, blunt-tipped, membranous, glabrous, sometimes ciliate at base, 2.5--2.75 mm long",
    calyx_lobe("2.5--2.75 mm"),
    calyx_form
  ),
  C(
    "corolla yellow to white when fresh, glabrous, lobes c. 5 mm long",
    flower_colour,
    corolla_lobe("c. 5 mm"),
    corolla_hairs
  ),
  C("stamens numerous", "stamens | count"),
  C("ovary glabrous, 1.5--2 mm high", ovary("1.5--2 mm"), ovary_hairs),
  C(
    "Fruits ellipsoid-ovoid, c. 1.3 x 0.6 cm, hardly ridged, glabrous",
    fruit_shape,
    fruit("c. 1.3 x 0.6 cm"),
    fruit_glabrous,
    "fruit | surface | hardly ridged"
  ),
  C("purple when fresh, drying brown", ripe("purple")),
  C("with persistent, more or less erect calyx lobes", fruit_calyx)
)

buxifolioides <- taxon(
  "Symplocos buxifolioides",
  "species",
  region = region,
  P(401),
  C(
    "Tree to 10 m tall, to 10 cm diameter",
    habit,
    height("to 10 m"),
    trunk("to 10 cm")
  ),
  C(
    "Twigs weakly, irregularly curved, smaller ones distinctly zigzag with nodes closely set, slender, up to 4 mm diameter, dark brown to black",
    twig_form,
    twig_size,
    twig_colour
  ),
  C(
    "young parts longitudinally ridged and sparsely appressed long-pilose",
    twigs_hairy("pilose", em = young),
    twig_surface
  ),
  C(
    "older parts becoming horizontally cracked, glabrescent, without prominently raised leaf scars",
    twig_surface,
    twig_glabrescent
  ),
  C("Leaves spirally arranged", arranged),
  C(
    "coriaceous, glabrous above, hairy to virtually glabrous below",
    texture,
    hairs(
      "leaf_hairs_adult_leaves",
      "hairy virtually_glabrous",
      "hairy glabrous"
    )
  ),
  C("drying olive-brown above, yellow-green below", dried),
  C(
    "blade broadly ovate-elliptic, 2.5--4.5 x 1--3 cm",
    blade("2.5--4.5 x 1--3 cm")
  ),
  C("base shortly attenuate", base),
  C(
    "margin revolute except sometimes at apex, shallowly, obscurely toothed from near base",
    posture,
    margin
  ),
  C("apex acute, shortly apiculate", apex),
  C("midrib narrowly channelled above", midrib),
  C("lateral veins (6--)7--8 pairs", side_veins),
  C("joining to form an intramarginal vein", vein),
  C(
    "intercostal venation reticulate, raised above and prominently raised below",
    net_veins
  ),
  C(
    "petiole 3.5--5 mm long, sharply flanged to base",
    petiole("3.5--5 mm"),
    petiole_form
  ),
  C(
    "Inflorescences in the axils of upper leaves and below on leafless twigs, 1--3-flowered racemes",
    inflorescence,
    flowers("1--3"),
    infl_form
  ),
  C(
    "axis 2--5(--9) mm long, shortly, moderately densely appressed-pilose",
    axis_length("2--5(--9) mm"),
    axis_hairs
  ),
  C("bracts early caducous", bract_kept),
  C("Flowers: pedicels to 0.5 mm long", pedicel("to 0.5 mm")),
  C(
    "calyx tube c. 0.3 mm long, lobes broadly ovate, chartaceous, ciliate almost to apex, moderately densely to sparsely appressed-hairy, c. 1 mm long",
    calyx_lobe("c. 1 mm"),
    "calyx tube | size",
    calyx_form
  ),
  C(
    "corolla white, glabrous, 3.5--4 mm long",
    flower_colour,
    corolla("3.5--4 mm"),
    corolla_hairs
  ),
  C(
    "ovary sparsely to densely appressed hairy, 1.5 mm high",
    ovary("1.5 mm"),
    ovary_hairs
  ),
  C(
    "Fruits solitary on a pedicel to 9 mm long",
    infr,
    "fruiting pedicel | size"
  ),
  C(
    "ovoid to curved ellipsoid, 1--1.5 x 0.5--0.7 cm, hardly to shallowly ridged",
    fruit_shape,
    fruit("1--1.5 x 0.5--0.7 cm"),
    "fruit | surface | hardly to shallowly ridged"
  ),
  C(
    "sparsely appressed-pilose to glabrescent",
    "fruit | indumentum | glabrescent"
  ),
  C("drying yellowish brown", "fruit | colour | dried"),
  C("with persistent and erect calyx lobes", fruit_calyx)
)

celastrifolia <- taxon(
  "Symplocos celastrifolia",
  "species",
  region = region,
  P(401),
  C(
    "Tree to 30 m tall, to 60 cm diameter",
    habit,
    height("to 30 m"),
    trunk("to 60 cm")
  ),
  C(
    "Bark smooth to scaly and lenticellate, brown or grey",
    bark_surface,
    bark_colour,
    "bark | surface | scaly and lenticellate"
  ),
  C(
    "inner bark red to yellow, exuding white sap",
    inner_bark,
    "inner bark | exudate"
  ),
  C("Sapwood white to yellow, soft", sapwood),
  C(
    "Twigs weakly curved, terete, to 4(--5) mm diameter, finely striate, glabrous",
    terete(),
    twigs_glabrous,
    twig_form,
    twig_size,
    twig_surface
  ),
  C("young parts typically rich or dark brown", twig_colour),
  C(
    "older parts grey-brown, sometimes with conspicuous pale, warty lenticels",
    twig_colour,
    twig_surface
  ),
  C("Leaves spirally arranged", arranged),
  C("chartaceous to thin-coriaceous", texture),
  C(
    "glabrous or sparsely appressed-pilose on midrib and veins below",
    "leaf | indumentum | glabrous or hairy on the veins"
  ),
  C(
    "drying olive-green often with a pattern of fine, dark marks parallel to the veins, to almost black above, usually considerably paler below",
    dried
  ),
  C(
    "blade elliptic to elliptic-obovate, (2--)6--8(--12) x (0.8--)2.5--4(--6) cm",
    blade("(2--)6--8(--12) x (0.8--)2.5--4(--6) cm")
  ),
  C("base attenuate", base),
  C("decurrent on petiole", "leaf base | shape | decurrent"),
  C(
    "margin usually distinctly, coarsely crenate with black glandular teeth, thickened, plane or slightly recurved",
    k("leaf_margin", "crenate", "toothed_crenate", q = "usually"),
    k("leaf_margin_posture", "plane recurved", "flat revolute"),
    "leaf margin | description | thickened"
  ),
  C("apex shortly acuminate, acumen to 1.3 cm long", apex, acumen),
  C(
    "midrib above broadly, shallowly impressed at least near leaf base to flat near leaf apex",
    midrib
  ),
  C(
    "lateral veins (6--)8--9(--11) pairs, fine, obscure",
    side_veins,
    side_vein_course
  ),
  C(
    "branching and merging with the reticulations towards margin to form an indistinct intramarginal vein",
    vein
  ),
  C(
    "petiole (3--)5--7(--12) mm long, flat or hardly channelled, flanged to base due to decurrence of lamina",
    petiole("(3--)5--7(--12) mm"),
    petiole_form
  ),
  C(
    "glabrous or occasionally hairy, drying dark",
    petiole_hairs,
    petiole_other
  ),
  C(
    "Inflorescences in the axils of upper leaves, many-flowered racemes to 9.5 cm long with up to 2 basal branches",
    inflorescence,
    infl_length("to 9.5 cm"),
    infl_form
  ),
  P(402),
  C("axis slender, shortly appressed-pilose", axis_hairs),
  C(
    "bracts and bracteoles keeled, caducous or persistent at anthesis, glabrous to rarely shortly, sparsely appressed-pilose especially on the keel, ciliate, to 2 mm long and 1.5 mm long, respectively",
    bract("to 2 mm"),
    bracteole("to 1.5 mm"),
    bract_form,
    bract_kept,
    bract_hairs
  ),
  C(
    "Flowers sessile or pedicellate (pedicel to 4 mm long)",
    pedicel("to 4 mm"),
    pedicel_form
  ),
  C(
    "calyx glabrous, tube to 1 mm long, lobes oblong-ovate, blunt, entire to minutely ciliate, drying pale, to 1.5 mm long",
    calyx_lobe("to 1.5 mm"),
    "calyx tube | size",
    calyx_form
  ),
  C(
    "corolla oblong-obovate, white and fragrant when fresh, glabrous, to 4 mm long",
    corolla_shape("oblong obovate"),
    flower_colour,
    fragrant,
    corolla("to 4 mm"),
    corolla_hairs
  ),
  C("stamens 25 to numerous", stamens("25 to numerous")),
  C("disk glabrous", disk),
  C(
    "ovary glabrous, drying darker than calyx, to 1 mm high, style glabrous",
    ovary("to 1 mm"),
    ovary_hairs,
    style_hairs
  ),
  C(
    "Fruits ovoid to almost globose, c. 1 x 0.7(--0.9) cm, smooth",
    fruit_shape,
    fruit("c. 1 x 0.7(--0.9) cm"),
    k("fruit_surface_texture", "smooth", "smooth")
  ),
  C(
    "ripening deep bluish-purple, drying warm-brown, glabrous",
    ripe("bluish purple", "blue purple"),
    fruit_glabrous
  ),
  C(
    "with conspicuous, erect and apically incurved to slightly spreading calyx lobes",
    fruit_calyx
  ),
  P(390),
  S("Ecology"),
  C(
    "Fruits of S. celastrifolia are water-dispersed",
    k(
      "dispersal_syndrome",
      "water-dispersed",
      "hydrochory",
      note = "From the Ecology paragraph of the genus."
    )
  )
)

cerasifolia <- taxon(
  "Symplocos cerasifolia",
  "species",
  region = region,
  P(402),
  C(
    "Tree to 20 m tall, to 21 cm diameter",
    habit,
    height("to 20 m"),
    trunk("to 21 cm")
  ),
  C("Bark smooth, grey to brown", bark_surface, bark_colour),
  C(
    "inner bark fibrous, red to brown, exuding some watery sap",
    inner_bark,
    "inner bark | exudate"
  ),
  C("Sapwood white to yellow", sapwood),
  C(
    "Twigs fairly straight, glabrous or with scattered weak hairs to more than 2 mm long",
    hairs("stem_hairs", "glabrous hairs", "glabrous hairy"),
    twig_form
  ),
  C(
    "minutely striate and shallowly grooved and red-brown near apex",
    twig_surface,
    twig_colour
  ),
  C(
    "older parts terete, coarsely striate, grey",
    terete(older),
    twig_surface,
    twig_colour
  ),
  C(
    "Terminal buds with ovate to orbicular, dark, ciliate, sparsely to densely appressed long-pilose, keeled scales to 7 mm long",
    buds
  ),
  C("Leaves spirally arranged", arranged),
  C("chartaceous to thin-coriaceous", texture),
  C(
    "with a few scattered hairs to virtually glabrous except on midrib and veins below",
    leaf_hairy("hairs", note = on_veins)
  ),
  P(404),
  C("drying olive-grey to olive-brown", dried),
  C(
    "blade elliptic to elliptic-obovate, (8--)11--17(--22) x (2.5--)3--6 cm",
    blade("(8--)11--17(--22) x (2.5--)3--6 cm")
  ),
  C("base narrowly to broadly cuneate-attenuate", base),
  C(
    "margin plane, bluntly black-glandular-tipped serrate, often with 1 to several shallower teeth between longer ones",
    k("leaf_margin", "serrate", "toothed_serrate"),
    posture
  ),
  C("apex acuminate, acumen 0.7--2.2 cm long", apex, acumen),
  C(
    "midrib finely channelled above, sparsely long-pilose to virtually glabrous below, warm-brown below",
    midrib,
    "midrib | indumentum"
  ),
  C(
    "lateral veins 9--12 pairs, more or less sunken above",
    side_veins,
    side_vein_course
  ),
  C(
    "looping and joining to form an indistinct intramarginal vein",
    vein
  ),
  C(
    "intercostal venation fine, irregularly, distantly, wavy-scalariform",
    net_veins
  ),
  C(
    "petiole 10--22 mm long, scarcely channelled, flanged near leaf blade or to base",
    petiole("10--22 mm"),
    petiole_form
  ),
  C(
    "glabrous or pilose as twig, drying same colour as twig",
    petiole_hairs,
    petiole_other
  ),
  C(
    "Inflorescences in the axils of upper leaves, 10(--15)-flowered spikes to 3.2 cm long",
    inflorescence,
    flowers("10(--15)"),
    infl_length("to 3.2 cm")
  ),
  C(
    "in bud spherical or resembling a short cone due to overlapping bracts",
    infl_form
  ),
  C("axis densely rufous-tomentose", axis_hairs),
  C(
    "bracts orbicular, rounded to emarginate, caducous, ciliate",
    bract_form,
    bract_kept
  ),
  C(
    "outermost ones almost glabrous, inner ones densely pale or rufous appressed-tomentose except on margins, to 6 mm long",
    bract("to 6 mm"),
    bract_hairs
  ),
  C(
    "bracteoles oblong, ciliate, tomentose, keeled, caducous or occasionally persistent at anthesis, c. 3.5 mm long",
    bracteole("c. 3.5 mm"),
    bracteole_form
  ),
  C("Flowers sessile", pedicel_form),
  C(
    "calyx glabrous, green when fresh, to 3.5 mm long, lobes triangular, 1--1.2 mm long",
    calyx_lobe("1--1.2 mm"),
    calyx_size,
    calyx_form
  ),
  C(
    "corolla lobes oblong-elliptic, white when fresh, glabrous, to 4 mm long",
    lobe_shape("oblong elliptic", "oblong elliptical"),
    flower_colour,
    corolla_lobe("to 4 mm"),
    corolla_hairs
  ),
  C(
    "stamens 50 or more, yellow when fresh",
    stamens("50 or more"),
    "stamens | colour"
  ),
  C("disk minutely hairy", disk),
  C(
    "ovary drying rich brown in contrast with paler calyx, glabrous, 0.7--1.5 mm high, style glabrous",
    ovary("0.7--1.5 mm"),
    ovary_hairs,
    style_hairs
  ),
  C("Fruits solitary or two per infructescence", infr),
  C(
    "ellipsoid-ovoid, occasionally ellipsoid-obovoid, 3.5(--4) x 2 cm",
    fruit_shape,
    fruit("3.5(--4) x 2 cm")
  ),
  C("glabrous", fruit_glabrous),
  C("not or faintly ridged", "fruit | surface | not or faintly ridged"),
  C("white to green to bluish green", fruit_colour),
  C(
    "calyx lobes or their remains inclined over the deeply sunken style-base",
    fruit_calyx
  )
)

cochinchinensis <- taxon(
  "Symplocos cochinchinensis",
  "species",
  region = region,
  P(404),
  C(
    "Tree to 35 m tall, to 50 cm diameter",
    habit,
    height("to 35 m"),
    trunk("to 50 cm")
  ),
  C(
    "Bark smooth, black, grey, brown or sometimes green",
    bark_surface,
    bark_colour
  ),
  C("inner bark orange to yellowish green", inner_bark),
  C("Sapwood white to yellow, medium hard", sapwood),
  C(
    "Twigs straight to obscurely zigzag, terete, coarsely striate",
    terete(),
    twig_form,
    twig_surface
  ),
  C(
    "younger parts densely shortly rufous tomentose to almost glabrous, pale to dark brown",
    hairs(
      "stem_hairs",
      "tomentose almost_glabrous",
      "hairy glabrous",
      em = young
    ),
    twig_colour
  ),
  P(405),
  C(
    "older parts glabrescent, grey to brown, sometimes with peeling bark",
    twig_glabrescent,
    twig_colour
  ),
  C("Terminal buds with pale to rufous indumentum", buds),
  C("Leaves spirally arranged", arranged),
  C("chartaceous to coriaceous", texture),
  C(
    "with scattered hairs to virtually glabrous above and similar to more densely hairy below",
    hairs(
      "leaf_hairs_adult_leaves",
      "hairs virtually_glabrous",
      "hairy glabrous"
    )
  ),
  C("drying olive-yellow, olive-green or olive-brown", dried),
  C(
    "blade elliptic to ovate-elliptic or obovate-elliptic to oblong, 6--18(--20) x 2--8(--9) cm",
    blade("6--18(--20) x 2--8(--9) cm")
  ),
  C("base cuneate to obtuse", base),
  C("hardly decurrent on petiole", "leaf base | shape | decurrent"),
  C("margin faintly to distinctly toothed", margin),
  C("apex short-acuminate", apex),
  C(
    "midrib channelled above at least near leaf base, glabrous to tomentose",
    midrib,
    "midrib | indumentum"
  ),
  C(
    "lateral veins 6--14 pairs, inconspicuous above, prominently raised below",
    side_veins,
    side_vein_course
  ),
  C(
    "not forming a distinct intramarginal vein",
    "lateral veins | description | no distinct intramarginal vein"
  ),
  C(
    "intercostal venation reticulate, inconspicuous above, distinct below",
    net_veins
  ),
  C(
    "petiole 6--20 mm long, channelled at least distally, tomentose as twig to glabrescent",
    petiole("6--20 mm"),
    petiole_form,
    petiole_hairs
  ),
  C(
    "Inflorescences in the axils of upper leaves, spikes or racemes bearing numerous flowers, to 9.5 cm long, with up to 3 basal branches",
    inflorescence,
    infl_length("to 9.5 cm"),
    infl_form
  ),
  C(
    "bracts and bracteoles 1--2 mm or longer",
    \(raw) {
      bract("1--2 mm", em = "bract and bracteole")(raw) |>
        filter(value_type == "minimum") |>
        mutate(
          notes = "Printed '1--2 mm or longer'; only the minimum is scored."
        )
    }
  ),
  C(
    "together forming a calicyle hiding the ovary or enveloping the base of the ovary, persistent after anthesis",
    bract_form,
    bract_kept
  ),
  C("Flowers: calyx appressedly pubescent to glabrous", calyx_form),
  C(
    "Fruits flask-shaped to globose, 0.5--1 x 0.4--0.8 cm",
    fruit_shape,
    fruit("0.5--1 x 0.4--0.8 cm"),
    "fruit | shape | flask-shaped"
  ),
  C(
    "calyx enlarged and forming a conical beak or not",
    fruit_calyx
  )
)

colombonensis <- taxon(
  "Symplocos colombonensis",
  "species",
  region = region,
  P(406),
  C("Shrub or treelet to 10 m tall", habit, height("to 10 m")),
  C(
    "Twigs somewhat zigzag, dark brown appressed-tomentose",
    twigs_hairy("tomentose"),
    twig_form
  ),
  C("Leaves alternately arranged", alternate),
  C(
    "glabrous above, sparsely appressed-pilose below especially on the margin",
    leaf_hairy("pilose")
  ),
  C("blade ovate, 4--9 x 1.5--3.5 cm", blade("4--9 x 1.5--3.5 cm")),
  C("base cuneate to rounded, often shortly attenuate", base),
  C(
    "margin often revolute, often sharply glandular-dentate",
    k("leaf_margin_posture", "revolute", "revolute", q = "often"),
    k("leaf_margin", "dentate", "toothed_dentate", q = "often")
  ),
  C("apex acuminate, acumen (0.7--)0.9--1.6 cm long", apex, acumen),
  C(
    "midrib channelled above, prominent below, appressed-pubescent",
    midrib,
    "midrib | indumentum"
  ),
  C(
    "lateral veins 7--11 pairs, arching upwards and joining with the reticulations towards the margin or into an inconspicuous intramarginal vein",
    side_veins,
    "lateral veins | description | intramarginal vein or not"
  ),
  C(
    "intercostal venation prominent, rather coarsely reticulate",
    net_veins
  ),
  C(
    "petiole 3--4 mm long, not swollen along its length, indumentum as that of twig",
    petiole("3--4 mm"),
    petiole_form,
    petiole_hairs
  ),
  C(
    "Inflorescences lax, 3-flowered racemes to 3 cm long",
    inflorescence,
    flowers("3"),
    infl_length("to 3 cm")
  ),
  C(
    "bracts and bracteoles soon caducous, pubescent",
    bract_kept,
    bract_hairs
  ),
  C(
    "Flowers: pedicel finely appressedly pubescent, 1--5 mm long",
    pedicel("1--5 mm"),
    "pedicel | indumentum"
  ),
  C(
    "calyx appressedly brown pilose, tube 2--3 mm long, lobes triangular, 1.5--2.5 mm long",
    calyx_lobe("1.5--2.5 mm"),
    "calyx tube | size",
    calyx_form
  ),
  C(
    "corolla glabrous or thinly red-hairy on the outside in bud, c. 5 mm long",
    corolla("c. 5 mm"),
    corolla_hairs
  ),
  C(
    "stamens c. 90 or more arranged in 5 distinct bundles, up to 7 mm long",
    stamens("90 or more"),
    v(
      "flower_stamen_length",
      "to 7 mm",
      note = "Longer than the corolla, as printed (p. 406)."
    ),
    "stamens | arrangement"
  ),
  C("disk glabrous or with some hairs, 5-glandular", disk),
  C(
    "ovary appressedly brown-pilose, 1.5--2 mm high",
    ovary("1.5--2 mm"),
    ovary_hairs
  ),
  C(
    "style glabrous, thickened towards the base, 4--5 mm long",
    style("4--5 mm"),
    style_hairs,
    "style | shape"
  ),
  C(
    "Fruits ovoid or ellipsoid, 1--1.5 x 0.6 mm",
    fruit_shape,
    "fruit | size | the printed unit, mm, seems a slip for cm (question 1)"
  ),
  C("with persistent calyx lobes", fruit_calyx)
)

costatifructa <- taxon(
  "Symplocos costatifructa",
  "species",
  region = region,
  P(407),
  C(
    "Treelet to 10 m tall, to 10 cm diameter",
    habit,
    height("to 10 m"),
    trunk("to 10 cm")
  ),
  C(
    "Bark smooth, hoop-marked, brown",
    bark_surface,
    bark_colour,
    "bark | surface | hoop-marked"
  ),
  C("inner bark white to pale brown, thin", inner_bark),
  C("Sapwood white or red-yellow", sapwood),
  C(
    "Twigs more or less curved, more than 4 mm diameter",
    twig_form,
    twig_size
  ),
  C(
    "young parts grooved, drying pale yellowish-green",
    twig_surface,
    "twigs | colour | dried"
  ),
  C(
    "older parts terete, striate, virtually glabrous, dark brown",
    terete(older),
    hairs("stem_hairs", "virtually_glabrous", "glabrous", em = older),
    twig_surface,
    twig_colour
  ),
  C(
    "Terminal buds prominent, lanceolate, appressed-pilose, drying brown",
    buds
  ),
  C(
    "Leaves spirally arranged, mostly located at or near apex of twig",
    arranged,
    "leaf | position"
  ),
  C(
    "coriaceous, slightly glossy at least above",
    texture,
    glossy
  ),
  C("both surfaces glabrous", leaf_glabrous),
  C("drying pale, yellow-green or buff-green", dried),
  C(
    "blade oblong-elliptic to obovate, 11--28(--35) x 4--8(--10) cm",
    blade("11--28(--35) x 4--8(--10) cm")
  ),
  C("base shortly attenuate", base),
  C("slightly decurrent on petiole", "leaf base | shape | decurrent"),
  C("margin recurved, obscurely toothed", posture, margin),
  C("apex acuminate, acumen to 2 cm long", apex, acumen),
  C("midrib and veins sunken above", midrib, side_vein_course),
  C("lateral veins 9--12 pairs", side_veins),
  C(
    "joining to form an intramarginal vein 6--12 mm from margin at its furthest point",
    vein_remote("6-12_mm_from_margin")
  ),
  C(
    "intercostal venation reticulate, distinct, raised on both surfaces",
    net_veins
  ),
  C(
    "petiole 12--16 mm long, shallowly channelled and shortly winged",
    petiole("12--16 mm"),
    petiole_form
  ),
  C(
    "glabrous, smooth, drying yellow-green",
    petiole_hairs,
    petiole_other
  ),
  C(
    "Inflorescences axillary, erect, simple or basally branched up to 10-flowered spikes, 1.5--2.5 cm long",
    inflorescence,
    flowers("to 10"),
    infl_length("1.5--2.5 cm"),
    infl_form
  ),
  C("axis appressedly to obliquely short-pilose", axis_hairs),
  C(
    "bracts lanceolate-ovate, caducous, leaving prominent crescent-shaped scars, appressedly long-pilose, to 5.5 x 1.5 mm",
    lw("flower_bract", "to 5.5 x 1.5 mm", em = "bract"),
    bract_form,
    bract_kept,
    bract_hairs
  ),
  C(
    "bracteoles triangular, caducous, to 0.3 x 0.6 mm",
    lw("flower_bracteole", "to 0.3 x 0.6 mm"),
    bracteole_form
  ),
  C(
    "Flowers: calyx glabrous, tube to 0.3 mm long, lobes broadly triangular, c. 0.5 mm long",
    calyx_lobe("c. 0.5 mm"),
    "calyx tube | size",
    calyx_form
  ),
  C(
    "corolla white when fresh, glabrous, tube to 0.75 mm long, lobes 5--6 x 2.5 mm",
    flower_colour,
    "corolla tube | size | 0.75 mm, below the allowed minimum of 1 mm",
    corolla_lobe("5--6 mm"),
    v("flower_petal_width", "2.5 mm", em = "corolla lobe"),
    corolla_hairs
  ),
  C(
    "stamens c. 35, cream when fresh",
    stamens("c. 35"),
    "stamens | colour"
  ),
  C("disk glabrous", disk),
  C(
    "ovary glabrous, c. 1.5 mm high, c. 1 mm diameter, stigma yellow when fresh",
    ovary("c. 1.5 mm"),
    v("flower_ovary_width", "c. 1 mm"),
    ovary_hairs,
    "stigma | colour"
  ),
  C("Infructescences to 4.5 cm long, bearing 1--2 fruits", infr),
  C(
    "Fruits ovoid, c. 3 x 1.5 cm, ribbed, glabrous, white or cream",
    fruit_shape,
    fruit("c. 3 x 1.5 cm"),
    ridged,
    fruit_glabrous,
    fruit_colour
  )
)

crassipes <- taxon(
  "Symplocos crassipes",
  "species",
  region = region,
  P(408),
  C(
    "Shrub or tree to 15(--23) m tall, to 50 cm diameter",
    habit,
    height("to 15(--23) m"),
    trunk("to 50 cm")
  ),
  C("Bark smooth, brown to dark brown or grey", bark_surface, bark_colour),
  C("inner bark pale yellow to brown, thin, hard", inner_bark),
  C(
    "Sapwood pale yellow to orange; heartwood medium hard",
    sapwood,
    "heartwood | description"
  ),
  C(
    "Twigs straight to obscurely zigzag, terete",
    terete(),
    twig_form
  ),
  C(
    "variously pubescent or pilose to glabrescent, medium to dark brown or grey",
    twig_glabrescent,
    twig_colour
  ),
  C("young parts striate; older parts almost smooth", twig_surface),
  C("Leaves spirally arranged, chartaceous", arranged, texture),
  C(
    "virtually glabrous above, glabrous to variously pilose below",
    leaf_both("glabrous pilose")
  ),
  C(
    "blade elliptic to ovate, 2--19 x 1--7.5 cm",
    blade("2--19 x 1--7.5 cm")
  ),
  C("base attenuate, cuneate, obtuse or rounded", base),
  C(
    "margin plane to recurved, obscurely to sharply toothed",
    posture,
    margin
  ),
  C("apex acuminate with acumen to 2.2 cm long", apex, acumen),
  C(
    "midrib channelled above, sparsely to densely hairy below",
    midrib,
    "midrib | indumentum"
  ),
  C(
    "lateral veins 3--11 pairs, ascending and curving for most of their length",
    side_veins,
    side_vein_course
  ),
  C(
    "joining to form an intramarginal vein or not",
    "lateral veins | description | intramarginal vein or not"
  ),
  C(
    "petiole 2--12 mm long, not swollen along its length",
    petiole("2--12 mm"),
    petiole_form
  ),
  C(
    "Inflorescences contracted, to 10-flowered, to 1.5 cm long, or flowers sessile in the leaf axils",
    k("inflorescence_type", "in_the_leaf_axils", "axillary"),
    flowers("to 10"),
    infl_length("to 1.5 cm"),
    infl_form
  ),
  C("axis, where present, variously hairy", axis_hairs),
  C(
    "bracts broadly ovate or elliptic to semi-orbicular, hairy, persistent at anthesis",
    bract_form,
    bract_hairs,
    bract_kept
  ),
  C("Flowers: calyx lobes hairy", calyx_form),
  C("ovary variously hairy", ovary_hairs),
  C("Infructescences mostly with 1--2 fruits", infr),
  C(
    "Fruits ovoid, ellipsoid, obovoid or cylindrical-ovoid, to 1.5 x 0.8 cm, somewhat curved, somewhat ridged",
    fruit_shape,
    fruit("to 1.5 x 0.8 cm"),
    ridged,
    fruit_form
  ),
  C("ripening pale or dark blue", fruit_colour),
  C("with erect to incurved calyx lobes forming a beak", fruit_calyx)
)

deflexa <- taxon(
  "Symplocos deflexa",
  "species",
  region = region,
  P(411),
  C(
    "Treelet to 6 m tall, 8 cm diameter",
    habit,
    height("to 6 m"),
    trunk("to 8 cm")
  ),
  C(
    "Twigs faintly zigzag, to c. 3 mm diameter",
    twig_form,
    twig_size
  ),
  C(
    "young parts apparently terete, striations, if any, obscured by a dense indumentum of oblique, rufous, pilose hairs from 0.2 to more than 1 mm long at a single point",
    twigs_hairy("pilose", em = young),
    twig_form
  ),
  C(
    "older parts terete, glabrescent, dark brown",
    terete(older),
    twig_glabrescent,
    twig_colour
  ),
  C("Leaves spirally arranged, chartaceous", arranged, texture),
  C(
    "virtually glabrous above, densely finely appressed to oblique pale pilose below",
    leaf_hairy("pilose")
  ),
  C(
    "drying olive-brown above, paler green to olive-green below",
    dried
  ),
  C("blade elliptic, 2--5 x 1--2.5 cm", blade("2--5 x 1--2.5 cm")),
  C("base rounded to obtuse", base),
  C(
    "margin finely, sharply brown-gland-tipped toothed, recurved to revolute, densely appressedly long-pilose",
    margin,
    posture,
    "leaf margin | indumentum"
  ),
  C("apex shortly (to 8 mm long) acuminate", apex, acumen),
  C(
    "midrib finely channelled above, with some indumentum at base, densely pilose as twig below",
    midrib,
    "midrib | indumentum"
  ),
  C(
    "lateral veins 5--8 pairs, merging into reticulations at margin, obscure above, distinct below",
    side_veins,
    side_vein_course
  ),
  C(
    "petiole to 3 mm long, shallowly channelled above, pilose as twig",
    petiole("to 3 mm"),
    petiole_form,
    petiole_hairs
  ),
  C(
    "Inflorescences lax, up to 6-flowered racemes 1--4 cm long, with or without a basal branch",
    inflorescence,
    flowers("to 6"),
    infl_length("1--4 cm"),
    infl_form
  ),
  C(
    "all parts except corolla, stamens, disk and style densely appressedly to obliquely pale rufous pilose",
    axis_hairs
  ),
  C(
    "bracts and bracteoles persistent, c. 5 x 3 and c. 3 x 1.5 mm respectively",
    lw("flower_bract", "c. 5 x 3 mm", em = "bract"),
    lw("flower_bracteole", "c. 3 x 1.5 mm"),
    bract_kept
  ),
  C(
    "Flowers fragrant; pedicels 2--4 mm long",
    fragrant,
    pedicel("2--4 mm")
  ),
  C(
    "calyx divided into obtuse and semi-elliptic to acute and triangular lobes c. 1.5 mm long",
    calyx_lobe("c. 1.5 mm"),
    calyx_form
  ),
  C(
    "petals glabrous or outer ones minutely appressedly hairy, 4--7 mm long",
    v("flower_petal_length", "4--7 mm"),
    corolla_hairs
  ),
  C("stamens 60--90", stamens("60--90")),
  C("disk low, 5-glandular, sparsely long-pilose", disk),
  C("ovary 1.5--2 mm high", ovary("1.5--2 mm")),
  C(
    "style gradually thickened towards base, sparsely long-pilose below, c. 5 mm long",
    style("c. 5 mm"),
    style_hairs,
    "style | shape"
  ),
  C("Infructescence axis turning downwards", infr),
  C(
    "Fruits rather few, ovoid-ellipsoid, to 1 x 0.5 cm, slightly curved, obscurely ridged",
    fruit_shape,
    fruit("to 1 x 0.5 cm"),
    ridged,
    fruit_form
  ),
  C(
    "sparsely appressed-pilose, drying pale",
    fruit_hairy("pilose"),
    "fruit | colour | dried"
  ),
  C(
    "with persistent, erect, calyx lobes more densely pilose than the fruit",
    fruit_calyx
  )
)

fasciculata <- taxon(
  "Symplocos fasciculata",
  "species",
  region = region,
  P(411),
  C(
    "Tree to 23(--35) m tall, to 45 cm diameter",
    habit,
    height("to 23(--35) m"),
    trunk("to 45 cm")
  ),
  C(
    "Bark smooth, pale to dark grey or brown, sometimes greenish",
    bark_surface,
    bark_colour
  ),
  C("inner bark white, pale yellow or green", inner_bark),
  C("Sapwood white or pale yellow", sapwood),
  C("Twigs faintly zigzag, slender to stout", twig_form),
  C(
    "young parts finely striate to distinctly grooved, pubescent, pilose to glabrescent, drying pale or medium-brown to greenish buff",
    twig_surface,
    twig_glabrescent,
    "twigs | colour | dried"
  ),
  C(
    "older parts terete, almost smooth, glabrescent, pale to dark brown",
    terete(older),
    twig_surface,
    twig_glabrescent,
    twig_colour
  ),
  P(412),
  C(
    "Leaves alternately to spirally arranged, chartaceous",
    alternate,
    arranged,
    texture
  ),
  C(
    "sparsely hairy to glabrescent above, densely to sparsely appressed-pilose below",
    leaf_glabrescent
  ),
  C("drying olive-green or olive-brown, paler below", dried),
  C(
    "blade elliptic, oblong-elliptic or ovate-elliptic, (3.5--)5--16.5(--19) x (0.9--)1.5--6 cm",
    blade("(3.5--)5--16.5(--19) x (0.9--)1.5--6 cm")
  ),
  C(
    "base shortly cordate or rounded to obtuse or cuneate, sometimes slightly asymmetric",
    base
  ),
  C("hardly attenuate", "leaf base | shape | hardly attenuate"),
  C(
    "margin plane to slightly recurved, distinctly, closely glandular toothed to almost entire with obscure, hardly raised teeth",
    posture,
    margin
  ),
  C(
    "apex attenuate, acumen 1--2 cm long",
    "leaf apex | shape",
    acumen
  ),
  C(
    "midrib finely channelled, pubescent on both surfaces",
    midrib,
    "midrib | indumentum"
  ),
  C(
    "lateral veins fine, (7--)8--10(--12) pairs, indistinct above",
    side_veins,
    side_vein_course
  ),
  C(
    "looping, branching and joining to form a faint (sometimes double) intramarginal vein",
    vein
  ),
  C("intercostal venation laxly reticulate", net_veins),
  C(
    "petiole 2.5--10 mm long, often drying dark",
    petiole("2.5--10 mm"),
    petiole_other
  ),
  C(
    "Inflorescences axillary, composed of fascicles to 3.5 cm long of several branched racemes",
    inflorescence,
    infl_length("to 3.5 cm"),
    infl_form
  ),
  C("axis appressed-pilose", axis_hairs),
  C(
    "bracts broadly ovate to orbicular, boat-shaped, spreading, often persistent at anthesis, appressed pilose",
    bract_form,
    bract_kept,
    bract_hairs
  ),
  C(
    "bracteoles at base of ovary or sometimes fused with immature fruit, persistent after anthesis, often minute",
    bracteole_form
  ),
  C("Flowers: pedicels 1--2.5 mm long", pedicel("1--2.5 mm")),
  C(
    "calyx less than 1 mm long, tube almost entirely divided into broadly ovate, moderately to sparsely pilose lobes",
    calyx_size,
    calyx_form
  ),
  C(
    "corolla oblong, white, glabrous, to 3.5 mm long",
    corolla_shape("oblong"),
    flower_colour,
    corolla("to 3.5 mm"),
    corolla_hairs
  ),
  C(
    "stamens at most 20, anthers yellow when fresh",
    stamens("to 20"),
    anthers_yellow
  ),
  C("disk minutely pilose", disk),
  C(
    "ovary with indumentum as inflorescence axis, to 0.7 mm high",
    ovary("to 0.7 mm"),
    ovary_hairs
  ),
  C(
    "style sparsely long-pilose, to 3 mm long",
    style("to 3 mm"),
    style_hairs
  ),
  C("Infructescence to 1.8 cm long", infr),
  C(
    "Fruits ovoid, c. 0.8 x 0.5 cm, obscurely ridged, glabrescent",
    fruit_shape,
    fruit("c. 0.8 x 0.5 cm"),
    ridged,
    "fruit | indumentum | glabrescent"
  ),
  C("ripening blue to black", fruit_colour),
  C(
    "with erect, apically incurved, glabrescent calyx lobes",
    fruit_calyx
  )
)

goodeniacea <- taxon(
  "Symplocos goodeniacea",
  "species",
  region = region,
  P(413),
  C(
    "Tree to 25 m tall, to 35 cm diameter",
    habit,
    height("to 25 m"),
    trunk("to 35 cm")
  ),
  C(
    "Bark lenticellate, hoop-marked, pale brown, c. 2.5 cm thick",
    bark_colour,
    v("bark_thickness", "c. 2.5 cm"),
    "bark | surface | lenticellate and hoop-marked"
  ),
  C("inner bark yellow to brown or pale greenish", inner_bark),
  C("Sapwood white or orange-yellow", sapwood),
  C(
    "Twigs stout, curved, finely striate, glabrous or with a few scattered hairs",
    hairs("stem_hairs", "glabrous hairs", "glabrous hairy"),
    twig_form,
    twig_surface
  ),
  C(
    "drying pale yellow-brown to green-brown",
    "twigs | colour | dried"
  ),
  C("young parts grooved to angular", angular, twig_surface),
  C(
    "Leaves spirally arranged, loosely clustered at the ends of twigs and more distantly spaced below",
    arranged
  ),
  C("coriaceous, slightly glossy", texture, k("leaf_surface_reflectivity")),
  C(
    "glabrescent or with a few scattered hairs on both surfaces",
    leaf_glabrescent
  ),
  C(
    "drying distinctly pale yellow-brown to pale yellow-green or yellow-grey",
    dried
  ),
  C(
    "blade elliptic to elliptic-oblong or elliptic-obovate, 16--31 x 5--9 cm",
    blade("16--31 x 5--9 cm")
  ),
  C("base attenuate", base),
  C("decurrent on petiole", "leaf base | shape | decurrent"),
  C("margin plane to recurved, obscurely toothed", posture, margin),
  C(
    "apex shortly acuminate, often partially folded when dry",
    apex,
    "leaf apex | description | folded when dry"
  ),
  C("midrib deeply channelled above", midrib),
  C("lateral veins (9--)10--11(--15) pairs", side_veins),
  C(
    "joining at least towards the apex to form an intramarginal vein",
    vein
  ),
  C("intercostal venation laxly and finely reticulate", net_veins),
  C(
    "petiole 18--40 mm long, narrowly winged and distinctly channelled above",
    petiole("18--40 mm"),
    petiole_form
  ),
  C(
    "Inflorescences many-flowered, basally branched or simple spikes to 5.2 cm long",
    inflorescence,
    infl_length("to 5.2 cm"),
    infl_form
  ),
  C("axis shortly appressed-pilose", axis_hairs),
  C(
    "bracts and bracteoles orbicular-ovate, slightly keeled, persistent, ciliate, glabrescent, to 2 x 2 and 1.5 x 1.3 mm respectively",
    lw("flower_bract", "to 2 x 2 mm", em = "bract"),
    lw("flower_bracteole", "to 1.5 x 1.3 mm"),
    bract_form,
    bract_kept,
    bract_hairs
  ),
  C(
    "Flowers: calyx glabrous, tube to 0.5 mm long with obtuse to rounded, ciliate lobes to 1.5 mm long",
    calyx_lobe("to 1.5 mm"),
    "calyx tube | size",
    calyx_form
  ),
  C(
    "corolla white when fresh, to 8 mm long, lobes oblong, ciliate",
    flower_colour,
    corolla("to 8 mm"),
    lobe_shape("oblong"),
    corolla_hairs
  ),
  C("ovary glabrous, to 1 mm high", ovary("to 1 mm"), ovary_hairs),
  C("stamens more than 100", stamens("more than 100")),
  C("disk annular, densely pilose to glabrescent", disk),
  C(
    "Fruits inversed pear-shaped, base almost globose, c. 1.3 x 1.2 cm, ridged, neck thick and more strongly ridged than the base",
    fruit("c. 1.3 x 1.2 cm"),
    ridged,
    "fruit | shape | pear-shaped, upside down"
  ),
  C("white ripening deep lilac", ripe("lilac", "purple")),
  C("with erect, apically incurved calyx lobes", fruit_calyx)
)

henschelii <- taxon(
  "Symplocos henschelii",
  "species",
  region = region,
  P(413),
  C(
    "Tree to 20(--35) m tall, to 40(--60) cm diameter",
    habit,
    height("to 20(--35) m"),
    trunk("to 40(--60) cm")
  ),
  C(
    "Bark smooth, pale grey, sometimes grey-brown, grey-green or brown, thin, soft",
    bark_surface,
    bark_colour,
    bark_other
  ),
  C("inner bark brittle, yellow", inner_bark),
  C(
    "Sapwood yellow or pale, moderately hard, moderately heavy",
    sapwood
  ),
  C(
    "Twigs often slightly zigzag, to 6 mm diameter, glabrous to tomentose",
    hairs("stem_hairs", "glabrous tomentose", "glabrous hairy"),
    twig_form,
    twig_size
  ),
  C(
    "normally drying pale buff in marked contrast to petioles and leaves",
    "twigs | colour | dried"
  ),
  C("young parts grooved and striate", twig_surface),
  C(
    "older parts terete and almost smooth",
    terete(older),
    twig_surface
  ),
  C("Leaves spirally arranged, chartaceous", arranged, texture),
  P(414),
  C(
    "virtually glabrous above, hairy to glabrescent below",
    leaf_glabrescent
  ),
  C(
    "drying dark to pale olive-brown to black above, paler olive-brown below, or sometimes patchily greenish-grey, especially above",
    dried
  ),
  C(
    "blade narrowly to broadly elliptic, (5.5--)7--16(--18.5) x (1--)3--6(--7.5) cm, slightly asymmetric at widest point",
    k(
      "leaf_shape",
      "narrowly_elliptic broadly_elliptic",
      "narrowly_elliptical widely_elliptical"
    ),
    lw("leaf", "(5.5--)7--16(--18.5) x (1--)3--6(--7.5) cm"),
    "leaf | shape | asymmetric at widest point"
  ),
  C("base cuneate", base),
  C(
    "decurrent as blunt ridges to base of petiole",
    "leaf base | shape | decurrent"
  ),
  C("margin entire, plane to recurved", margin, posture),
  C("apex acuminate, acumen to 2 cm long", apex, acumen),
  C("midrib finely channelled above", midrib),
  C(
    "lateral veins 5--9 pairs, distant, indistinct above, usually forming a wide angle with midrib",
    side_veins,
    side_vein_course
  ),
  C(
    "branching and joining to form an indistinct, double intramarginal vein, tomentose as midrib below",
    vein,
    "lateral veins | indumentum"
  ),
  C("intercostal venation laxly reticulate", net_veins),
  C(
    "petiole (4--)7--13 mm long, shallowly channelled to base",
    petiole("(4--)7--13 mm"),
    petiole_form
  ),
  C(
    "indumentum as or denser than that of twig, normally drying almost black",
    petiole_hairs,
    petiole_other
  ),
  C(
    "Inflorescences many-flowered racemes to 6.5 cm long, in the axils of apical leaves",
    k(
      "inflorescence_type",
      "racemes in_the_axils_of_apical_leaves",
      "raceme axillary"
    ),
    infl_length("to 6.5 cm"),
    infl_form
  ),
  C(
    "axis, bracts, bracteoles, calyx, and ovary densely short grey-pilose",
    axis_hairs
  ),
  C(
    "bracts and bracteoles ovate, bracts caducous, bracteoles persistent or not, to 5 and 2.5 mm long respectively",
    bract("to 5 mm"),
    bracteole("to 2.5 mm"),
    bract_form,
    bract_kept
  ),
  C(
    "Flowers sessile or with pedicels to 5 mm long",
    pedicel("to 5 mm"),
    pedicel_form
  ),
  C(
    "calyx to 3.5 mm long with triangular to rounded lobes to 1.5 mm long",
    calyx_lobe("to 1.5 mm"),
    calyx_size,
    calyx_form
  ),
  C(
    "corolla white and fragrant when fresh, shortly, densely grey-pilose on the outside, to 33 mm long",
    flower_colour,
    fragrant,
    corolla("to 33 mm"),
    corolla_hairs
  ),
  C(
    "tube to 23 mm long, lobes spatulate, to 14 mm long",
    v("flower_tube_length", "to 23 mm", em = "corolla tube"),
    lobe_shape("spatulate", "spathulate"),
    corolla_lobe("to 14 mm")
  ),
  C(
    "stamens joined in staminal tube for most of their length, anthers yellow",
    stamen_tube,
    anthers_yellow
  ),
  C("disk absent", disk),
  C("ovary to 5 mm high", ovary("to 5 mm")),
  C(
    "style green, appressedly white-pilose, more densely so at its bulbous base, stigma yellow",
    k("flower_style_colour", "green", "green"),
    style_hairs,
    "stigma | colour"
  ),
  C("Infructescences with 1--3 fruits", infr),
  C(
    "Fruits ellipsoid to obovoid, to 5 x 2.6 cm",
    fruit_shape,
    fruit("to 5 x 2.6 cm")
  ),
  C(
    "appressed-pilose to glabrescent, green",
    fruit_colour,
    "fruit | indumentum | glabrescent"
  ),
  C(
    "with erect calyx lobes surrounding the appressed-hairy, bulbous style base",
    fruit_calyx
  )
)

iliaspaiensis <- taxon(
  "Symplocos iliaspaiensis",
  "species",
  region = region,
  P(416),
  C(
    "Shrub or small tree to 13 m tall, to 20 cm diameter",
    habit,
    height("to 13 m"),
    trunk("to 20 cm")
  ),
  C("Bark smooth, pale", bark_surface, "bark | colour | pale"),
  C("inner bark white to yellow, thick", inner_bark),
  C("Sapwood white", sapwood),
  C(
    "Twigs straight or curved, grooved, usually with fine, sharp ridges from petiole base, terete below, finely striate",
    twig_form,
    twig_surface
  ),
  C(
    "glabrous or with scattered white hairs, drying pale greenish buff or greenish yellow",
    hairs("stem_hairs", "glabrous hairs", "glabrous hairy"),
    "twigs | colour | dried"
  ),
  C(
    "Leaves spirally arranged, chartaceous to thin-coriaceous",
    arranged,
    texture
  ),
  C(
    "appearing bullate due to the raised or sunken lateral veins",
    "leaf | surface | bullate"
  ),
  C(
    "entirely glabrous or with scattered appressed colourless hairs",
    leaf_both("glabrous hairs")
  ),
  C("drying pale grey-green to yellowish grey-green", dried),
  C(
    "blade elliptic, ovate-elliptic or obovate-elliptic, (6.5--)9.5--30.5 x (2.5--)3--8.5 cm",
    blade("(6.5--)9.5--30.5 x (2.5--)3--8.5 cm")
  ),
  C("base cuneate to long-attenuate", base),
  C("shortly decurrent on petiole", "leaf base | shape | decurrent"),
  C(
    "margin plane to recurved, shallowly, distantly blunt-toothed",
    posture,
    margin
  ),
  C("apex sharply acuminate, acumen to 3 cm long", apex, acumen),
  C("midrib narrowly channelled above", midrib),
  C(
    "lateral veins 5--11 pairs, curved from the base, finely raised or sunken above",
    side_veins,
    side_vein_course
  ),
  C(
    "looping and joining to form a distinct intramarginal vein 4 mm or more distant from the margin",
    vein_remote("4_mm_or_more_distant_from_the_margin")
  ),
  C(
    "intercostal venation fine, closely reticulate, raised and prominent on both surfaces",
    net_veins
  ),
  C(
    "petiole 5--20 mm long, channelled above, with sharp flanges from decurrent leaf blade, diminishing to a finely raised line near petiole base, glabrous",
    petiole("5--20 mm"),
    petiole_form,
    petiole_hairs
  ),
  C(
    "Inflorescences in the axils of upper leaves, fascicles of sessile flowers or unbranched or branched racemes or fascicles of such racemes to 6.5 cm long",
    inflorescence,
    infl_length("to 6.5 cm"),
    infl_form
  ),
  C("axis glabrous to moderately densely appressed-hairy", axis_hairs),
  C(
    "bracts and bracteoles broadly ovate, keeled, membranous, pale, persistent in fruit, glabrous or with appressed hairs on keel and ciliate margins, to 2(--2.5) mm and 1(--1.6) mm long respectively",
    bract("to 2(--2.5) mm"),
    bracteole("to 1(--1.6) mm"),
    bract_form,
    bract_kept,
    bract_hairs
  ),
  C(
    "Flowers almost sessile to pedicellate (pedicels to 8 mm long)",
    pedicel("to 8 mm"),
    pedicel_form
  ),
  C(
    "calyx spreading, yellow when fresh, translucent when dry, to 1.7 mm long, almost completely divided into rounded or broadly ovate, overlapping, glabrous, ciliate lobes",
    calyx_size,
    calyx_form
  ),
  C(
    "corolla lobes oblong-elliptic, white when fresh, drying pale, glabrous, ciliate, to 5.5 mm long",
    lobe_shape("oblong elliptic", "oblong elliptical"),
    flower_colour,
    corolla_lobe("to 5.5 mm"),
    corolla_hairs
  ),
  C(
    "stamens c. 30--100, anthers and filaments yellow",
    stamens("c. 30--100"),
    anthers_yellow,
    "filaments | colour"
  ),
  C(
    "ovary glabrous, to 1.2 mm high, style white when fresh",
    ovary("to 1.2 mm"),
    k("flower_style_colour", "white", "white"),
    ovary_hairs
  ),
  C("Immature infructescences to 7 cm long", infr),
  C(
    "Immature fruits flask-shaped with cylindrical neck, to 1.3 x 0.5 cm, somewhat ridged, glabrous, pale blue-grey, with erect calyx lobes",
    "fruit | description | immature"
  )
)

laeteviridis <- taxon(
  "Symplocos laeteviridis",
  "species",
  region = region,
  P(417),
  C(
    "Shrub or tree to 23 m tall, to 20 cm diameter",
    habit,
    height("to 23 m"),
    trunk("to 20 cm")
  ),
  C("Bark smooth, brown, green or grey", bark_surface, bark_colour),
  C("inner bark green to orange", inner_bark),
  C("Sapwood white to yellow", sapwood),
  C("Twigs weakly zigzag, terete", terete(), twig_form),
  C(
    "young parts grooved or striate and pubescent to patently short- or long-pilose to glabrous",
    hairs(
      "stem_hairs",
      "pubescent pilose glabrous",
      "hairy glabrous",
      em = young
    ),
    twig_surface
  ),
  C(
    "older parts less hairy to glabrescent, medium to dark brown",
    twig_glabrescent,
    twig_colour
  ),
  C("Leaves alternately to spirally arranged", alternate, arranged),
  C("chartaceous to subcoriaceous", texture),
  C(
    "glabrous on both surfaces to variously tomentose below",
    leaf_both("glabrous tomentose")
  ),
  C("drying olive-green, olive-brown or warm-brown", dried),
  C(
    "blade ovate, lanceolate, oblong-ovate, oblong-lanceolate or elliptic, 1.5--13.5 x 0.7--4.5 cm",
    blade("1.5--13.5 x 0.7--4.5 cm")
  ),
  C(
    "base cuneate, rounded, obtuse, subcordate or cordate, sometimes somewhat asymmetric",
    base
  ),
  P(418),
  C(
    "margin more or less entire to closely, bluntly or sharply dentate",
    margin
  ),
  C(
    "apex short or long attenuate, often asymmetric",
    "leaf apex | shape"
  ),
  C("midrib channelled above", midrib),
  C("lateral veins 3--9 pairs", side_veins),
  C("joining to form looped, intramarginal vein", vein),
  C(
    "petiole 1.5--4 mm long, variously tomentose",
    petiole("1.5--4 mm"),
    petiole_hairs
  ),
  C(
    "Inflorescences commonly arising simultaneously from the axils of 6--12 or more distal leaves",
    k(
      "inflorescence_type",
      "from_the_axils_of_distal_leaves",
      "axillary"
    ),
    infl_form
  ),
  C(
    "simple or branched racemes, pairs of racemes or spikes to 6.5 cm long",
    inflorescence,
    infl_length("to 6.5 cm")
  ),
  C("axis hairy to glabrous", axis_hairs),
  C(
    "bracts and bracteoles soon caducous, appressed hairy",
    bract_kept,
    bract_hairs
  ),
  C("Flowers: calyx lobes hairy to virtually glabrous", calyx_form),
  C("ovary appressed hairy to glabrous", ovary_hairs),
  C(
    "Fruits ovoid, to 1 x 0.7 cm, sometimes somewhat curved, smooth to ridged",
    fruit_shape,
    fruit("to 1 x 0.7 cm"),
    ridged,
    fruit_form
  ),
  C("reddish green ripening blue", ripe("blue")),
  C(
    "with persistent, often somewhat twisted calyx lobes which may be spreading, erect and/or incurved on a single fruit",
    fruit_calyx
  )
)

odoratissima <- taxon(
  "Symplocos odoratissima",
  "species",
  region = region,
  P(421),
  C(
    "Tree to 28 m tall, to 50 cm diameter",
    habit,
    height("to 28 m"),
    trunk("to 50 cm")
  ),
  C(
    "Bark smooth to scaly, pale to dark brown or grey",
    bark_surface,
    k(
      "bark_colour",
      "pale_brown dark_brown grey",
      "brown_light brown_dark grey"
    ),
    "bark | surface | scaly"
  ),
  C("inner bark white to yellow", inner_bark),
  C("Sapwood yellow to brown", sapwood),
  C("Twigs straight to curved", twig_form),
  C(
    "young parts grooved, striate to almost smooth, puberulous and/or patently pilose to virtually glabrous, warm to dark brown",
    hairs(
      "stem_hairs",
      "puberulous pilose virtually_glabrous",
      "hairy glabrous",
      em = young
    ),
    twig_surface,
    twig_colour
  ),
  C(
    "older parts terete, striate to almost smooth, sparsely to moderately densely patent-pilose, glabrescent",
    terete(older),
    twig_surface,
    twig_glabrescent
  ),
  C(
    "Leaves spirally arranged, chartaceous to coriaceous",
    arranged,
    texture
  ),
  C(
    "glabrous above, glabrous or pilose below, especially on the veins",
    leaf_both("glabrous pilose")
  ),
  C("drying olive-brown, olive-green or chocolate-brown", dried),
  C(
    "blade elliptic to obovate-elliptic, 6.5--32 x 2.5--13.5 cm",
    blade("6.5--32 x 2.5--13.5 cm")
  ),
  C(
    "base cuneate, acuminate to almost rounded",
    k("leaf_base_shape", "cuneate", "cuneate"),
    "leaf base | shape | acuminate to almost rounded"
  ),
  C("margin toothed to entire, plane to recurved", margin, posture),
  C("apex blunt-tipped acuminate", apex),
  C("midrib finely channelled above", midrib),
  C("lateral veins 8--13 pairs", side_veins),
  C(
    "joining to form an intramarginal vein or only joined at apex",
    "lateral veins | description | intramarginal vein or not"
  ),
  C(
    "intercostal veins more or less perpendicular to lateral veins",
    net_veins
  ),
  C(
    "petiole 6--35 mm long, shallowly channelled to almost terete, slender to stout, glabrous or puberulous",
    petiole("6--35 mm"),
    petiole_form,
    petiole_hairs
  ),
  C(
    "Inflorescences in the axils of apical leaves, many-flowered panicles 5--17 cm long, sometimes only branched near base",
    inflorescence,
    infl_length("5--17 cm"),
    infl_form
  ),
  C(
    "axis (as also bracts, bracteoles, ovary and calyx) rusty tomentellous",
    axis_hairs
  ),
  C(
    "bracts early caducous, to 1.5 mm long",
    bract("to 1.5 mm"),
    bract_kept
  ),
  C(
    "bracteoles caducous, to 1.2 mm long",
    bracteole("to 1.2 mm"),
    bracteole_form
  ),
  C(
    "Flowers sessile or with pedicels to 6 mm long, minute",
    pedicel("to 6 mm"),
    pedicel_form
  ),
  C(
    "calyx tube 0.3--1 mm long, lobes to 1.5 mm long, blunt",
    calyx_lobe("to 1.5 mm"),
    "calyx tube | size",
    calyx_form
  ),
  C(
    "corolla oblong-ovate, white to yellow when fresh, usually tomentellous at least in bud, to 4 mm long",
    corolla_shape("oblong ovate"),
    flower_colour,
    corolla("to 4 mm"),
    corolla_hairs
  ),
  C(
    "stamens more than 100, anthers yellow when fresh",
    stamens("more than 100"),
    anthers_yellow
  ),
  C("disk hairy with 5 conspicuous glands", disk),
  C("ovary 0.75--1.75 mm high", ovary("0.75--1.75 mm")),
  C(
    "style pilose towards conical base, c. 4 mm long",
    style("c. 4 mm"),
    style_hairs
  ),
  C("Infructescence often with rather few fruits", infr),
  C(
    "Fruits pear-shaped, obliquely ovoid to almost globular, 8--25 x 5--20 mm, obscurely ridged",
    fruit_shape,
    fruit("8--25 x 5--20 mm"),
    ridged
  ),
  C(
    "glabrous or tomentellous, ripening blue",
    hairs("fruit_surface_hairs", "glabrous tomentellous", "glabrous hairy"),
    fruit_colour
  ),
  C(
    "with remains of calyx lobes spreading, erect or incurved over the hardly sunken disk and style base",
    fruit_calyx
  ),
  C(
    "pericarp thin and fleshy or thick and woody",
    "pericarp | description | fleshy or woody"
  )
)

ophirensis <- taxon(
  "Symplocos ophirensis",
  "species",
  region = region,
  P(422),
  C(
    "Tree to 30 m tall, to 33 cm diameter",
    habit,
    height("to 30 m"),
    trunk("to 33 cm")
  ),
  C("Bark smooth, brown or grey", bark_surface, bark_colour),
  C("inner bark pale brown", inner_bark),
  C("Sapwood white to yellow", sapwood),
  C(
    "Twigs straight to curved, occasionally obscurely zigzag, grooved",
    twig_form,
    twig_surface
  ),
  C(
    "young parts virtually glabrous",
    hairs("stem_hairs", "virtually_glabrous", "glabrous", em = young)
  ),
  C("older parts terete and striate", terete(older), twig_surface),
  C(
    "Leaves spirally arranged, chartaceous to thin-coriaceous",
    arranged,
    texture
  ),
  C(
    "glabrous above, glabrous to sparsely appressed-hairy below",
    leaf_both("glabrous hairy")
  ),
  C("drying pale to dark olive-green or olive-brown", dried),
  C(
    "blade ovate-elliptic, elliptic to elliptic-obovate, 4.5--18 x 1.5--8 cm",
    blade("4.5--18 x 1.5--8 cm")
  ),
  C("base acute to obtuse, more or less attenuate", base),
  C(
    "margin almost entire to dentate, plane to recurved",
    margin,
    posture
  ),
  P(423),
  C(
    "apex shortly acuminate to long-attenuate, acumen to 2 cm long, often curved",
    apex,
    acumen
  ),
  C("midrib finely, sometimes shallowly channelled above", midrib),
  C(
    "lateral veins 5--14 pairs, indistinct above, curved towards the margins",
    side_veins,
    side_vein_course
  ),
  C(
    "forming a distinct, looped, intramarginal vein, sometimes with a second, less distinct, intramarginal vein",
    vein
  ),
  C("intercostal venation lax", net_veins),
  C(
    "petiole 3--15 mm long, channelled or not, narrowly flanged to base or nearly to base, glabrous to sparsely pilose at base",
    petiole("3--15 mm"),
    petiole_form,
    petiole_hairs
  ),
  C(
    "Inflorescences simple or basally branched, 5--10(or more)-flowered spikes or racemes, to 2.7 cm long",
    inflorescence,
    \(raw) {
      mutate(
        flowers("5 or more")(raw),
        notes = "Printed '5--10(or more)'; only the minimum is scored."
      )
    },
    infl_length("to 2.7 cm"),
    infl_form
  ),
  C(
    "axis glabrous to more or less appressed-pilose, often less densely so near base",
    axis_hairs
  ),
  C(
    "bracts and bracteoles ovate, keeled, persistent sometimes to fruiting stage or caducous, appressedly pilose to glabrescent, to 1.5(--4) mm long",
    bract("to 1.5(--4) mm", em = "bract and bracteole"),
    bract_form,
    bract_kept,
    bract_hairs
  ),
  C(
    "Flowers minute, sessile or pedicellate with the pedicels to 3 mm long",
    pedicel("to 3 mm"),
    pedicel_form
  ),
  C("calyx to 1.3 mm long", calyx_size),
  C(
    "lobes rounded to blunt triangular, margin usually appearing paler than rest of calyx and ovary, ciliate, shortly appressed-pilose to almost glabrous at margin, usually markedly less hairy than ovary, or both calyx and ovary virtually glabrous, to 1 mm long",
    calyx_lobe("to 1 mm"),
    calyx_form
  ),
  C(
    "corolla white to yellow when fresh, 2--4.5 mm long",
    flower_colour,
    corolla("2--4.5 mm")
  ),
  C(
    "stamens more than 25, anthers yellow when fresh",
    stamens("more than 25"),
    anthers_yellow
  ),
  C(
    "ovary densely short-appressed-hairy to virtually glabrous, 0.5--1.3 mm high",
    ovary("0.5--1.3 mm"),
    ovary_hairs
  ),
  C("Infructescences with up to exceptionally five fruits", infr),
  C(
    "Fruits ovoid, ovoid-ellipsoid to flask-shaped, c. 0.9 x 0.6 cm",
    fruit_shape,
    fruit("c. 0.9 x 0.6 cm"),
    "fruit | shape | flask-shaped"
  ),
  C(
    "with or without prominent irregular ridges especially near base",
    "fruit | surface | ridged or not"
  ),
  C(
    "virtually glabrous or finely appressed-hairy, ripening blue to deep purple",
    hairs(
      "fruit_surface_hairs",
      "virtually_glabrous hairy",
      "glabrous hairy"
    ),
    fruit_colour
  ),
  C(
    "with erect or apically incurved calyx lobes surrounding the persistent style base",
    fruit_calyx
  )
)

hirtistylis <- taxon(
  "Symplocos pendula var. hirtistylis",
  "variety",
  region = region,
  P(425),
  C(
    "Tree to 24 m tall, to 30 cm diameter",
    habit,
    height("to 24 m"),
    trunk("to 30 cm")
  ),
  C(
    "Bark smooth to rugose, dark brown",
    k("bark_texture", "smooth rugose", "smooth rough"),
    bark_colour
  ),
  C("inner bark red", inner_bark),
  C("Sapwood yellow or cream, hard", sapwood),
  C(
    "Twigs crooked or curved, terete but with prominently raised petiole scars which when closely set give the twig a knobbly appearance",
    terete(),
    twig_form,
    twig_surface
  ),
  C(
    "young parts striate, sometimes ridged from below persistent petiole scars, sparsely to densely appressed short-pilose, brown to black, often with red tinge",
    twigs_hairy("pilose", em = young),
    twig_surface,
    twig_colour
  ),
  C(
    "older parts horizontally cracked, glabrescent",
    twig_surface,
    twig_glabrescent
  ),
  C("Leaves spirally arranged, thin-coriaceous", arranged, texture),
  C("glabrous on both surfaces", leaf_glabrous),
  C(
    "drying grey-green, olive-brown, chocolate-brown or almost black",
    dried
  ),
  C(
    "blade elliptic, broadly elliptic-obovate to almost orbicular, 1.5--10 x 1--5 cm",
    k(
      "leaf_shape",
      "elliptic broadly_elliptic obovate orbicular",
      "elliptical widely_elliptical obovate orbicular"
    ),
    lw("leaf", "1.5--10 x 1--5 cm")
  ),
  C("base shortly attenuate to cuneate", base),
  C("decurrent on petiole", "leaf base | shape | decurrent"),
  C(
    "margin inconspicuously to conspicuously distantly blunt-toothed, plane to recurved",
    margin,
    posture
  ),
  C("apex shortly blunt to sharp-acuminate to rounded", apex),
  C(
    "midrib above finely channelled, glabrescent or pubescent to pilose at least towards leaf base, with scattered appressed hairs, to glabrescent below",
    midrib,
    "midrib | indumentum"
  ),
  C(
    "lateral veins 5--8(--10) pairs, inconspicuous above",
    side_veins,
    side_vein_course
  ),
  C(
    "branching towards margin to form an indistinct double intramarginal vein",
    vein
  ),
  C(
    "intercostal venation lax, some almost as prominent as veins below",
    net_veins
  ),
  C(
    "petiole (1--)4--10 mm long, shallowly channelled with narrow flanges to base",
    petiole("(1--)4--10 mm"),
    petiole_form
  ),
  C(
    "indumentum as twig, more or less rugulose, drying dark",
    petiole_hairs,
    petiole_other
  ),
  C(
    "Inflorescences 1--5-flowered spikes or racemes to 2.2 cm long",
    inflorescence,
    flowers("1--5"),
    infl_length("to 2.2 cm")
  ),
  C(
    "axis contracted, densely appressed buff-pilose (as are bracts, bracteoles, calyx and ovary)",
    axis_hairs
  ),
  C(
    "bracts and bracteoles triangular, keeled, spreading at anthesis, persistent sometimes to fruit stage or not, to 2 mm and 1 mm long respectively",
    bract("to 2 mm"),
    bracteole("to 1 mm"),
    bract_form,
    bract_kept
  ),
  C(
    "Flowers sessile or occasionally pedicellate with the pedicel to 3 mm long",
    pedicel("to 3 mm"),
    pedicel_form
  ),
  C(
    "calyx tube reddish-green when fresh, to 2.5 mm long, including rounded lobes to 1.3 mm long",
    calyx_lobe("to 1.3 mm"),
    calyx_size,
    calyx_form
  ),
  C(
    "corolla white, cream or pink and fragrant when fresh, to 13 mm long",
    flower_colour,
    fragrant,
    corolla("to 13 mm")
  ),
  C(
    "forming a tube for part of its length, lobes spatulate, appressed-pilose on outer surface, less densely pilose to glabrous within",
    lobe_shape("spatulate", "spathulate"),
    "corolla tube | size | part of its length",
    corolla_hairs
  ),
  C(
    "stamens joined in a tube for most of their length",
    stamen_tube
  ),
  C("ovary to 2 mm high", ovary("to 2 mm")),
  C("style base swollen, densely appressed-hairy", style_hairs),
  C("Infructescences bearing 1 or 2 fruits", infr),
  C(
    "Fruits ellipsoid, c. 1 x 0.7 cm",
    fruit_shape,
    fruit("c. 1 x 0.7 cm")
  ),
  C(
    "short-pilose, especially towards the apex, reddish green",
    fruit_hairy("pilose"),
    fruit_colour
  ),
  C(
    "with calyx lobes surrounding the protruding, swollen, densely pilose style base",
    fruit_calyx
  )
)

polyandra <- taxon(
  "Symplocos polyandra",
  "species",
  region = region,
  P(426),
  C(
    "Tree to 32 m tall, to 40 cm diameter",
    habit,
    height("to 32 m"),
    trunk("to 40 cm")
  ),
  C(
    "Bark deeply or finely fissured or cracked, occasionally scaly or smooth, pale to dark grey or brown to black, hard",
    bark_surface,
    bark_colour,
    "bark | surface | scaly or cracked"
  ),
  C("inner bark white or pale yellow to brown", inner_bark),
  C(
    "Sapwood white to pale yellow or brown, moderately heavy",
    sapwood
  ),
  C(
    "Twigs stout, straight to curved, tapering, c. 5 mm diameter at apex",
    twig_form,
    twig_size
  ),
  C(
    "young parts somewhat angular due to a conspicuous sharp ridge from the base of each petiole scar",
    angular,
    twig_surface
  ),
  C(
    "densely short rufous-tomentose to sparsely puberulous, red-brown",
    twigs_hairy("tomentose puberulous", em = young),
    twig_colour
  ),
  C(
    "older parts more or less terete, with many prominent, heart-shaped petiole scars and ridges from petiole scar bases still apparent, glabrescent, becoming pale grey-brown",
    terete(older),
    twig_surface,
    twig_glabrescent,
    twig_colour
  ),
  C(
    "Leaves spirally arranged, crowded towards the end of twigs",
    arranged
  ),
  C("coriaceous, slightly glossy above", texture, glossy),
  C(
    "virtually glabrous or with scattered appressed hairs on both surfaces",
    leaf_both("virtually_glabrous hairs")
  ),
  C("drying olive-brown, olive-green or olive-yellow", dried),
  C(
    "blade elliptic-obovate to elliptic-oblong, 9--23 x (3--)4--8.5 cm",
    blade("9--23 x (3--)4--8.5 cm")
  ),
  C("base cuneate, attenuate", base),
  C(
    "decurrent as sharp flanges on petiole",
    "leaf base | shape | decurrent"
  ),
  C(
    "margin entire, thickened, recurved or not",
    margin,
    "leaf margin | description | recurved or not"
  ),
  C("apex rounded or bluntly obtuse to bluntly acute", apex),
  C("midrib impressed above, sharp below", midrib),
  C(
    "lateral veins 11--14 pairs, obscure, especially above",
    side_veins,
    side_vein_course
  ),
  C(
    "branching and joining towards margin to form an indistinct intramarginal vein",
    vein
  ),
  C(
    "intercostal venation laxly reticulate, almost as prominent as lateral veins",
    net_veins
  ),
  C(
    "petiole 15--32 mm long, sharply keeled beneath, sharply flanged to base, rounded and more or less ridged above",
    petiole("15--32 mm"),
    petiole_form
  ),
  C(
    "indumentum as twig, rugulose, drying dark",
    petiole_hairs,
    petiole_other
  ),
  C(
    "Inflorescences several to many, occurring on older twigs beneath leaves, many-flowered spikes 2--8 cm long",
    k("inflorescence_type", "spikes", "spike"),
    infl_length("2--8 cm"),
    infl_form
  ),
  C(
    "axis densely or sparsely rusty appressed-tomentose, as are bracts, bracteoles, calyx (except towards margins of lobes) and ovary",
    axis_hairs
  ),
  C(
    "bracts and bracteoles persistent to fruiting stage, to 2 mm and 1.5 mm long respectively",
    bract("to 2 mm"),
    bracteole("to 1.5 mm"),
    bract_kept
  ),
  C(
    "Flowers: calyx to 3 mm long, lobes to 1.5 mm long, rounded and becoming glabrous towards apex",
    calyx_lobe("to 1.5 mm"),
    calyx_size,
    calyx_form
  ),
  C(
    "corolla white to cream when fresh, fragrant, glabrous to sparsely pilose on inner surface, to 6 mm long",
    flower_colour,
    fragrant,
    corolla("to 6 mm"),
    corolla_hairs
  ),
  C(
    "stamens numerous, anthers yellow when fresh",
    anthers_yellow,
    "stamens | count"
  ),
  C("disk sparsely hairy, pulvinate", disk),
  C("ovary to 2 mm high", ovary("to 2 mm")),
  C(
    "Fruits ellipsoid-ovoid, c. 1.2 x 0.7 cm",
    fruit_shape,
    fruit("c. 1.2 x 0.7 cm")
  ),
  C(
    "appressed short-tomentose to glabrescent, ripening violet",
    ripe("violet", "purple"),
    "fruit | indumentum | glabrescent"
  ),
  C("with erect, persistent calyx lobes", fruit_calyx)
)

rubiginosa <- taxon(
  "Symplocos rubiginosa",
  "species",
  region = region,
  P(429),
  C(
    "Tree 8--30 m tall, 15--50 cm diameter",
    habit,
    height("8--30 m"),
    trunk("15--50 cm")
  ),
  C("Bark smooth, brown", bark_surface, bark_colour),
  C("inner bark brittle, cream", inner_bark),
  C("Sapwood pink, soft", sapwood),
  C(
    "Twigs straight, stout, to 5 mm diameter at apex",
    twig_form,
    twig_size
  ),
  C(
    "young parts deeply grooved and finely striate, densely rufous-tomentose, pale to warm-brown",
    twigs_hairy("tomentose", em = young),
    twig_surface,
    twig_colour
  ),
  C(
    "older parts terete, without horizontal cracks, glabrescent, pale brown",
    terete(older),
    twig_surface,
    twig_glabrescent,
    twig_colour
  ),
  C(
    "Leaves spirally arranged, sometimes clustered at intervals along twig",
    arranged
  ),
  C("chartaceous to thin-coriaceous", texture),
  C(
    "virtually glabrous above, moderately densely appressed to patent-scabrous below, especially on midrib and veins",
    leaf_hairy("appressed_to_patent-scabrous")
  ),
  C("drying pale olive-green to yellow-green", dried),
  C(
    "blade elliptic-obovate, 15--40 x 5.5--14 cm",
    blade("15--40 x 5.5--14 cm")
  ),
  C("base cuneate", base),
  C(
    "shortly decurrent as narrow flanges only at top of petiole",
    "leaf base | shape | decurrent"
  ),
  C("margin plane, coarsely sharply double-toothed", posture, margin),
  C(
    "apex more or less abruptly acuminate, acumen to 2 cm long",
    apex,
    acumen
  ),
  C("midrib finely channelled above, prominent below", midrib),
  C("lateral veins 7--11 pairs", side_veins),
  C(
    "if joining to form an intramarginal vein then only towards the leaf apex and the intramarginal vein indistinct",
    "lateral veins | description | intramarginal vein or not"
  ),
  C(
    "intercostal venation distinct, veins more or less perpendicular to the lateral veins",
    net_veins
  ),
  C(
    "petiole 7--15 mm long, flat or scarcely channelled above, thickened, indumentum and colour as twig",
    petiole("7--15 mm"),
    petiole_form,
    petiole_hairs
  ),
  C(
    "Inflorescences in the axils of upper leaves or lower down the twig, spikes to 3(--9) cm long, bearing 5--10 flowers",
    inflorescence,
    infl_length("to 3(--9) cm"),
    flowers("5--10"),
    infl_form
  ),
  C(
    "appearing cone-like in bud due to overlapping bracts before elongation of axis",
    infl_form
  ),
  C("axis tomentose as twig", axis_hairs),
  C(
    "bracts ovate, boat-shaped, caducous at anthesis (as are bracteoles), densely silky-pubescent (as are bracteoles, calyx and ovary) to 7 mm long",
    bract("to 7 mm"),
    bract_form,
    bract_kept,
    bract_hairs
  ),
  C(
    "bracteoles narrowly ovate-oblong, to 3.5 mm long",
    bracteole("to 3.5 mm"),
    bracteole_form
  ),
  C(
    "Flowers: calyx to 3.5 mm long, lobes narrowly triangular, c. 1.5 mm long, or appearing longer when symmetrically torn at sinus",
    calyx_lobe("c. 1.5 mm"),
    calyx_size,
    calyx_form
  ),
  C(
    "corolla white when fresh, outer surface sparsely pilose at base, c. 6 mm long, lobes oblong-ovate",
    flower_colour,
    corolla("c. 6 mm"),
    lobe_shape("oblong ovate"),
    corolla_hairs
  ),
  C("stamens more than 60", stamens("more than 60")),
  C("disk glabrous", disk),
  C("ovary to 2 mm high", ovary("to 2 mm")),
  C("Infructescence with up to 4 fruits", infr),
  C(
    "Fruits ovoid, to 1.3 x 0.8 cm",
    fruit_shape,
    fruit("to 1.3 x 0.8 cm")
  ),
  C(
    "patently pilose to glabrous, white ripening pale blue and drying pale brown",
    hairs("fruit_surface_hairs", "pilose glabrous", "hairy glabrous"),
    ripe("blue")
  ),
  C("with erect, persistent calyx lobes", fruit_calyx)
)

tricoccata <- taxon(
  "Symplocos tricoccata",
  "species",
  region = region,
  P(430),
  C(
    "Shrub or treelet to 10 m tall, to 15 cm diameter",
    habit,
    height("to 10 m"),
    trunk("to 15 cm")
  ),
  C(
    "Bark smooth, pale green, pale brown, grey or black",
    bark_surface,
    k(
      "bark_colour",
      "pale_green pale_brown grey black",
      "green brown_light grey black"
    )
  ),
  C("inner bark pale green, yellow or brown", inner_bark),
  C("Sapwood white, pale yellow or brown, medium hard", sapwood),
  C(
    "Twigs straight or curved, occasionally faintly zigzag, glabrous",
    twigs_glabrous,
    twig_form
  ),
  C(
    "young parts shallowly grooved and finely striate, drying pale green to pale yellow-green",
    twig_surface,
    "twigs | colour | dried"
  ),
  C(
    "older parts almost smooth and terete, drying with brown patches",
    terete(older),
    twig_surface,
    "twigs | colour | dried"
  ),
  C(
    "Leaves spirally arranged, thin-coriaceous, sometimes slightly glossy above",
    arranged,
    texture,
    k(
      "leaf_surface_reflectivity",
      "glossy",
      "shiny",
      em = "upper surface",
      q = "sometimes"
    )
  ),
  C(
    "virtually glabrous or with scattered white hairs on both surfaces",
    leaf_both("virtually_glabrous hairs")
  ),
  C(
    "drying pale green, pale yellow-green or pale grey-green",
    dried
  ),
  C(
    "blade elliptic to ovate-elliptic, often somewhat asymmetric, 6--29 x 3--13 cm",
    k("leaf_shape", "elliptic ovate", "elliptical ovate"),
    lw("leaf", "6--29 x 3--13 cm"),
    "leaf | shape | asymmetric"
  ),
  C("base shortly attenuate to cuneate", base),
  C(
    "shortly decurrent on petiole as flanges only near junction with the blade",
    "leaf base | shape | decurrent"
  ),
  C(
    "margin recurved, sharply or indistinctly brown-gland-tipped toothed with a hardly raised brown gland dot between most pairs of glandular teeth",
    posture,
    margin
  ),
  C(
    "apex acuminate, acumen sometimes curved, to 2 cm long",
    k("leaf_apex_shape", "acuminate", "acuminate"),
    acumen
  ),
  C(
    "midrib channelled and glabrous or virtually so above",
    midrib,
    "midrib | indumentum"
  ),
  C(
    "lateral veins 5--10 pairs, flat or sometimes shallowly channelled above, raised below, distant",
    side_veins,
    side_vein_course
  ),
  C(
    "ascending near margin but not forming a distinct intramarginal vein except sometimes towards the leaf apex",
    "lateral veins | description | no distinct intramarginal vein"
  ),
  C(
    "intercostal venation lax, more or less transverse to lateral veins, merging with reticulations, usually distinct and raised above",
    net_veins
  ),
  C(
    "petiole 5--15 mm long, shallowly channelled almost to base",
    petiole("5--15 mm"),
    petiole_form
  ),
  C(
    "glabrous or with some hairs in the channel, drying the same colour as the twig",
    petiole_hairs,
    petiole_other
  ),
  C(
    "Inflorescences fascicles or very short spikes or racemes, 4--8-flowered",
    inflorescence,
    flowers("4--8"),
    infl_form
  ),
  C(
    "axis glabrous, to 0.5 cm long",
    axis_length("to 0.5 cm"),
    axis_hairs
  ),
  C(
    "bracts broadly ovate to orbicular, boat-shaped, early caducous (as are bracteoles) ciliate, glabrous or pilose, c. 1.75 mm long",
    bract("c. 1.75 mm"),
    bract_form,
    bract_kept,
    bract_hairs
  ),
  C(
    "bracteoles narrow oblong, ciliate and glabrous, to 0.3 x 1.5 mm",
    \(raw) {
      bind_rows(
        bracteole("to 1.5 mm")(raw),
        v("flower_bracteole_width", "to 0.3 mm")(raw)
      ) |>
        mutate(
          notes = "Printed 'to 0.3 x 1.5 mm' for narrow oblong bracteoles; read as width x length."
        )
    },
    bracteole_form
  ),
  C(
    "Flowers sessile or with the pedicel to 1 mm long",
    pedicel("to 1 mm"),
    pedicel_form
  ),
  C(
    "calyx c. 2 mm long, lobes often spreading to reflexed at anthesis, triangular, pale yellow-translucent contrasting with darker calyx tube and ovary, minutely ciliate, glabrous or with some hairs, 1--1.75 mm long",
    calyx_lobe("1--1.75 mm"),
    calyx_size,
    calyx_form
  ),
  C(
    "corolla oblong-ovate, white or purple when fresh, translucent, glabrous, to 8 mm long",
    corolla_shape("oblong ovate"),
    flower_colour,
    corolla("to 8 mm"),
    corolla_hairs
  ),
  C("stamens 40 to more than 100", stamens("40 to more than 100")),
  C("disk 5-glandular", disk),
  C("ovary glabrous, to 2 mm high", ovary("to 2 mm"), ovary_hairs),
  C(
    "style glabrous, conical base with some hairs to softly short-pilose, to 7 mm long",
    style("to 7 mm"),
    style_hairs
  ),
  C("Infructescences with up to 4 fruits", infr),
  C(
    "Fruits curved, ellipsoid-ovoid, to 2 x 0.6 cm",
    k(
      "fruit_shape",
      "curved ellipsoid ovoid",
      "curved ellipsoid ovoid"
    ),
    fruit("to 2 x 0.6 cm")
  ),
  C(
    "more or less triangular in cross section with 3 cells defined by grooves (sulci)",
    "fruit | shape | triangular in cross section"
  ),
  C(
    "surface coarsly rugulose, corky, becoming longitudinally fibrous ridged",
    k("fruit_surface_texture", "rugulose", "wrinkled"),
    k("fruit_constitution", "corky", "corky"),
    "fruit | surface | fibrous ridges with age"
  ),
  C(
    "glabrous to sparsely puberulent, white ripening purple to blue",
    hairs("fruit_surface_hairs", "glabrous puberulent", "glabrous hairy"),
    ripe("purple blue")
  ),
  C(
    "with persistent, erect to apically incurved calyx lobes",
    fruit_calyx
  )
)

zizyphoides <- taxon(
  "Symplocos zizyphoides",
  "species",
  region = region,
  P(431),
  C("Shrub or treelet to 10 m tall", habit, height("to 10 m")),
  C(
    "Twigs often distinctly zigzag, terete, to 5 mm diameter, striate, appressed brown-pilose",
    terete(),
    twigs_hairy("pilose"),
    twig_form,
    twig_size,
    twig_surface
  ),
  C(
    "older parts terete, without horizontal cracks, glabrescent, medium to dark brown",
    terete(older),
    twig_surface,
    twig_glabrescent,
    twig_colour
  ),
  C(
    "Leaves alternate, thin-coriaceous, slightly glossy, finely rugulose above",
    alternate,
    texture,
    k("leaf_surface_reflectivity"),
    "leaf | surface | rugulose"
  ),
  C(
    "virtually glabrous or moderately dense appressed-pilose below",
    leaf_both("virtually_glabrous pilose")
  ),
  C(
    "drying olive-brown above, pale yellow-brown or yellow-green below",
    dried
  ),
  C(
    "blade ovate, 1.5--5.5 x 0.6--2.5 cm",
    blade("1.5--5.5 x 0.6--2.5 cm")
  ),
  C("base cuneate to rounded to slightly cordate", base),
  C("hardly decurrent on petiole", "leaf base | shape | decurrent"),
  C(
    "margin recurved to revolute, finely sharp-toothed, more densely appressed-pilose than the leaf undersurface",
    posture,
    margin,
    "leaf margin | indumentum"
  ),
  C("apex shortly acuminate", apex),
  C(
    "midrib finely channelled above, appressed pilose below",
    midrib,
    "midrib | indumentum"
  ),
  C(
    "lateral veins (4--)6(--9) pairs, obscure above, merging with the somewhat lax reticulations towards the margin, intramarginal vein sometimes discernible",
    side_veins,
    "lateral veins | description | intramarginal vein or not"
  ),
  C(
    "petiole 1--2 mm long, channelled above, indumentum as twig",
    petiole("1--2 mm"),
    petiole_form,
    petiole_hairs
  ),
  C(
    "Inflorescences 1--4-flowered racemes or flowers solitary",
    inflorescence,
    flowers("1--4")
  ),
  C(
    "axis appressed brown-pilose (as are pedicels, bracts and bracteoles)",
    axis_hairs
  ),
  C(
    "bracts caducous, keeled, to 4 mm long",
    bract("to 4 mm"),
    bract_form,
    bract_kept
  ),
  C(
    "bracteoles caducous, 1.5--3 mm long",
    bracteole("1.5--3 mm"),
    bracteole_form
  ),
  C(
    "Flowers shortly pedicellate except sometimes the uppermost flower, pedicel 5--12 mm long",
    pedicel("5--12 mm"),
    pedicel_form
  ),
  C(
    "calyx to 2 mm long, lobes reflexed at anthesis, pale, triangular, ciliate, sparsely pilose to glabrous, to 1.5 mm long",
    calyx_lobe("to 1.5 mm"),
    calyx_size,
    calyx_form
  ),
  C(
    "corolla white when fresh, glabrous, 4--6 mm long",
    flower_colour,
    corolla("4--6 mm"),
    corolla_hairs
  ),
  C("stamens 40 to more than 100", stamens("40 to more than 100")),
  C("disk glabrous or with some minute hairs", disk),
  C(
    "ovary to 1.5 mm high, style glabrous or with some hairs",
    ovary("to 1.5 mm"),
    style_hairs
  ),
  C(
    "Fruits cylindrical-ellipsoid to ovoid, 1--1.2 x 0.5--0.6 cm, sometimes slightly curved",
    fruit_shape,
    fruit("1--1.2 x 0.5--0.6 cm"),
    fruit_form
  ),
  C(
    "moderately dense short-pilose, ripening purple to blackish, drying dark brown",
    fruit_hairy("pilose"),
    ripe("purple blackish", "purple black")
  )
)

# ---- species described only in the key ---------------------------------------
key_lead <- S("Key to Symplocos species (lead)")
key_annotation <- S("Key to Symplocos species (annotation)")

brachybotrys <- taxon(
  "Symplocos brachybotrys",
  "species",
  region = region,
  P(391),
  key_lead,
  C("Twigs straight", twig_form),
  C("Leaves ovate to elliptic", shape),
  C("margin sharply to obscurely black-tipped toothed", margin),
  C(
    "Petiole 3--4 mm long",
    "petiole | size | repeated in the text after the name"
  ),
  C(
    "Fruits c. 1 x 0.5 cm",
    "fruit | size | repeated in the text after the name"
  ),
  key_annotation,
  C("Shrub to 1 m tall", habit, height("to 1 m")),
  C(
    "Twigs straight, marked with pale or prominent and raised scars of fallen leaves",
    twig_form,
    twig_surface
  ),
  C(
    "young parts finely striate with scattered, appressed hairs",
    twigs_hairy("hairs", em = young),
    twig_surface
  ),
  C(
    "older parts with horizontal cracks, glabrescent",
    twig_surface,
    twig_glabrescent
  ),
  C(
    "Leaves spirally arranged, thin-coriaceous, slightly glossy below",
    arranged,
    texture,
    k("leaf_surface_reflectivity", em = "lower surface")
  ),
  C("drying olive-brown", dried),
  C(
    "both surfaces sparsely appressed-hairy to glabrescent",
    leaf_glabrescent
  ),
  C(
    "blade ovate to elliptic, 3.5--7 x 1.4--3.6 cm",
    blade("3.5--7 x 1.4--3.6 cm")
  ),
  C("base acute to rounded to barely cordate", base),
  C(
    "margin plane to slightly recurved, sharply to obscurely black-tipped toothed",
    posture,
    margin
  ),
  C(
    "apex short-acuminate with acumen to 0.7 cm long or bluntly obtuse",
    k("leaf_apex_shape", "acuminate obtuse", "acuminate obtuse"),
    acumen
  ),
  C("midrib channelled above", midrib),
  C(
    "lateral veins 6--9 pairs, distinct below",
    side_veins,
    side_vein_course
  ),
  C(
    "branching and joining near the margin to form a looped, double intramarginal vein",
    vein,
    k(
      "leaf_intramarginal_vein_position",
      "near_the_margin",
      "close_to_margin"
    )
  ),
  C(
    "intercostal venation closely reticulate, raised on both surfaces but especially distinct below",
    net_veins
  ),
  C(
    "petiole 3--4 mm long, deeply channelled to the base, rugulose",
    petiole("3--4 mm"),
    petiole_form
  ),
  C("Inflorescence a short spike", inflorescence),
  C(
    "axis to 0.7 cm long, 1--3-flowered, appressed-pubescent",
    axis_length("to 0.7 cm"),
    flowers("1--3"),
    axis_hairs
  ),
  C(
    "bracts caducous, densely appressed golden-pilose, 2--4 mm long",
    bract("2--4 mm"),
    bract_kept,
    bract_hairs
  ),
  C("Flowers sessile", pedicel_form),
  C(
    "calyx golden pilose, divided into elliptic lobes c. 3 mm long",
    calyx_lobe("c. 3 mm"),
    calyx_form
  ),
  C(
    "corolla white in bud, c. 6 mm long",
    corolla("c. 6 mm"),
    "corolla | colour | in bud"
  ),
  C("stamens c. 100", stamens("c. 100")),
  C("disk inconspicuous, glabrous", disk),
  C(
    "ovary c. 1 mm high, golden pilose",
    ovary("c. 1 mm"),
    ovary_hairs
  ),
  C("style glabrous, c. 4 mm long", style("c. 4 mm"), style_hairs),
  C(
    "Fruits ovoid to ellipsoid, c. 1 x 0.5 cm, intense indigo-blue",
    fruit_shape,
    fruit("c. 1 x 0.5 cm"),
    fruit_colour
  ),
  C(
    "Endemic in Borneo. In Sabah, known only from Mt. Kinabalu, Kota Belud district (e.g., Clemens 32525). In Sarawak, recorded from G. Berumput, Lundu district in the extreme SW (e.g., S 47366). In montane forest at 1300--1800 m altitude.",
    text
  )
)

gambliana <- taxon(
  "Symplocos gambliana",
  "species",
  region = region,
  P(392),
  key_lead,
  C(
    "Petiole at most 10 mm long",
    "petiole | size | repeated in the text after the name"
  ),
  C("Lateral veins 6--8 pairs", side_veins),
  C(
    "Inflorescences to 6 cm long",
    "inflorescence | size | repeated in the text after the name"
  ),
  key_annotation,
  C(
    "Twigs straight, older parts grooved, glabrous",
    hairs("stem_hairs", "glabrous", "glabrous", em = older),
    twig_form,
    twig_surface
  ),
  C(
    "Leaves slightly glossy above, glabrous",
    glossy,
    leaf_glabrous
  ),
  C("drying olive-yellow-green", dried),
  C(
    "blade more or less elliptic, 6--9 x 3--4.5 cm",
    blade("6--9 x 3--4.5 cm")
  ),
  C("base acute, attenuate", base),
  C("margin entire, recurved", margin, posture),
  C(
    "apex abruptly obliquely acuminate, folded when dry",
    apex,
    "leaf apex | description | folded when dry"
  ),
  C("lateral veins 6--8 pairs", side_veins),
  C(
    "joining into a looped, faintly prominent intramarginal vein",
    vein
  ),
  C(
    "petiole 5--10 mm long, drying dark",
    petiole("5--10 mm"),
    petiole_other
  ),
  C(
    "Inflorescence a lax spike or basally branched raceme to 6 cm long",
    inflorescence,
    infl_length("to 6 cm"),
    infl_form
  ),
  C("axis glabrous", axis_hairs),
  C("bracts and bracteoles soon caducous", bract_kept),
  C(
    "Flowers c. 10; pedicel less than 1 mm long",
    flowers("c. 10"),
    pedicel("to 1 mm")
  ),
  C(
    "calyx entirely divided into semi-orbicular, ciliate, 0.75--1.5 mm long lobes",
    calyx_lobe("0.75--1.5 mm"),
    calyx_form
  ),
  C(
    "lobe margin markedly paler than the rest of the calyx and the ovary",
    calyx_form
  ),
  C(
    "corolla white when fresh, sweet-scented, ciliolate, often with some minute hairs on the outside, c. 5 mm long",
    flower_colour,
    fragrant,
    corolla("c. 5 mm"),
    corolla_hairs
  ),
  C("stamens c. 50", stamens("c. 50")),
  C("disk 5-glandular", disk),
  C("ovary glabrous, c. 1 mm high", ovary("c. 1 mm"), ovary_hairs),
  C(
    "style minutely pilose at the base, otherwise glabrous, c. 4 mm long",
    style("c. 4 mm"),
    style_hairs
  ),
  C("Fruits unknown", "fruit | knowledge | unknown"),
  C("Endemic in Sarawak. Only known from the type.", text)
)

leochaii <- taxon(
  "Symplocos leochaii",
  "species",
  region = region,
  P(393),
  key_lead,
  C("Petiole terete, swollen along its length", petiole_form),
  C(
    "Midrib swollen from junction with petiole for a distance to 9 mm",
    midrib
  ),
  C("Lateral veins prominent below", side_vein_course),
  C(
    "looping and joining to form a distinct intramarginal vein at least 5 mm distant from the leaf margin",
    vein_remote("at_least_5_mm_distant_from_the_leaf_margin")
  ),
  C(
    "Fruits cylindrical with apex narrowed then expanded below persistent, erect calyx lobes",
    fruit_shape,
    "fruit apex | shape",
    fruit_calyx
  ),
  key_annotation,
  C("Treelet to 4 m tall", habit, height("to 4 m")),
  C("Bark brown", bark_colour),
  C(
    "Twigs slightly zigzag, to 4 mm diameter, glabrous",
    twigs_glabrous,
    twig_form,
    twig_size
  ),
  C("older parts without horizontal cracks", twig_surface),
  C("Leaves spirally arranged, chartaceous", arranged, texture),
  C(
    "glabrous or with scattered, appressed hairs below",
    leaf_both("glabrous hairs")
  ),
  C("drying buff to olive-green", dried),
  C(
    "blade ovate to narrowly elliptic, 10--32 x 4.5--10 cm",
    blade("10--32 x 4.5--10 cm")
  ),
  C("base obtuse to slightly cordate", base),
  C(
    "margin plane to slightly recurved, finely serrate with shallow, brown-gland-tipped teeth",
    posture,
    k("leaf_margin", "serrate", "toothed_serrate")
  ),
  C("apex acuminate, acumen to 2.5 cm long", apex, acumen),
  C(
    "midrib deeply, finely channelled above, pilose below",
    midrib,
    "midrib | indumentum"
  ),
  C(
    "lateral veins 6--16 pairs, prominent below",
    side_veins,
    side_vein_course
  ),
  C(
    "looping and joining into a distinct, intramarginal vein at least 5 mm distant from the margin",
    vein_remote("at_least_5_mm_distant_from_the_margin")
  ),
  C(
    "intercostal venation scalariform-reticulate, distinct, close, raised on both surfaces",
    net_veins
  ),
  C(
    "petiole 4--12 mm long, terete, swollen along its length with the swelling sometimes continuing for up to 9 mm along the base of midrib, rugulose",
    petiole("4--12 mm"),
    petiole_form
  ),
  C(
    "Inflorescences simple or basally branched spikes to 3.7 cm long",
    inflorescence,
    infl_length("to 3.7 cm"),
    infl_form
  ),
  C("axis densely golden pilose", axis_hairs),
  C(
    "bracts lanceolate, keeled, persistent after anthesis or not, to 3.5 mm long",
    bract("to 3.5 mm"),
    bract_form,
    bract_kept
  ),
  C(
    "bracteoles persistent or not, 0.8--1.2 mm long",
    bracteole("0.8--1.2 mm"),
    bracteole_form
  ),
  C(
    "Flowers closely set, sessile",
    pedicel_form,
    "flower | arrangement"
  ),
  C(
    "calyx divided almost to the base, to 1.5 mm long, lobes ovate",
    calyx_size,
    calyx_form
  ),
  C(
    "corolla white when fresh, c. 5 mm long",
    flower_colour,
    corolla("c. 5 mm")
  ),
  C("stamens numerous", "stamens | count"),
  C("disk pilose", disk),
  C(
    "ovary golden or white pilose, to 1 mm high",
    ovary("to 1 mm"),
    ovary_hairs
  ),
  C("style glabrous, c. 4 mm long", style("c. 4 mm"), style_hairs),
  C(
    "Fruits cylindrical, c. 1.6 x 0.5 cm, narrowing then expanding below persistent, erect calyx lobes, slightly ridged",
    fruit_shape,
    fruit("c. 1.6 x 0.5 cm"),
    ridged,
    fruit_calyx
  ),
  C(
    "sparsely short-pilose, pale greenish-white when young, becoming reddish, ripening blue",
    fruit_hairy("pilose"),
    ripe("blue")
  ),
  C(
    "Endemic in Sarawak. Known only from Bt. Peninjau, Lanjak-Entimau Wildlife Sanctuary, Lubok Antu district (e.g., S 77540, S 78224 and the type collection) and Sg. Balui, Belaga district (e.g., Zainuddin AZ 5700). In primary or logged-over mixed dipterocarp forests, at 500--900 m altitude, on ridges or steep slopes on yellow sandy clay soil.",
    text
  )
)

trichomarginalis <- taxon(
  "Symplocos trichomarginalis",
  "species",
  region = region,
  P(395),
  key_lead,
  C("Leaves alternate", alternate),
  key_annotation,
  C("Shrub 1--4 m tall", habit, height("1--4 m")),
  C(
    "Twigs often zigzag, appressedly brown pilose",
    twigs_hairy("pilose"),
    twig_form
  ),
  C("Leaves alternately arranged", alternate),
  C("sparsely appressedly pilose below", leaf_hairy("pilose")),
  C(
    "blade elliptic, 2--3.5 x 1.25--1.75 cm",
    blade("2--3.5 x 1.25--1.75 cm")
  ),
  C("base cuneate to rounded", base),
  C(
    "margin recurved, finely glandular dentate, conspicuously densely appressedly brown-pilose below (as is midrib below)",
    posture,
    margin,
    "leaf margin | indumentum"
  ),
  C("apex acuminate", apex),
  C("lateral veins 5--7 pairs", side_veins),
  C("petiole 2--4 mm long", petiole("2--4 mm")),
  C(
    "Inflorescences: bracts brown-pilose, often several, persistent, the 2 uppermost 3--5 x 1--3 mm",
    lw("flower_bract", "3--5 x 1--3 mm", em = "uppermost bracts"),
    bract_hairs,
    bract_kept
  ),
  C(
    "Flowers solitary, pedicel to 1 cm long",
    k("inflorescence_type", "solitary", "solitary"),
    pedicel("to 1 cm")
  ),
  C(
    "calyx (and ovary) loosely appressed-pilose, divided into narrowly elliptic, acute lobes c. 3 mm long",
    calyx_lobe("c. 3 mm"),
    calyx_form
  ),
  C("corolla c. 4 mm long", corolla("c. 4 mm")),
  C("stamens c. 50", stamens("c. 50")),
  C("disk glabrous", disk),
  C("ovary c. 1 mm high", ovary("c. 1 mm")),
  C("style glabrous, c. 5 mm long", style("c. 5 mm"), style_hairs),
  C(
    "Fruits sparsely pilose, ellipsoid to ovoid, c. 0.9 x 0.4 cm",
    fruit_hairy("pilose"),
    fruit_shape,
    fruit("c. 0.9 x 0.4 cm")
  ),
  C("green to deep indigo when ripe", ripe("indigo", "blue")),
  C(
    "Endemic in Sabah. Known only from Mt. Kinabalu, Kota Belud district (e.g., Clemens 32559, Clemens 40028 and the type), at 1500--2400 m altitude in open places and forest edges.",
    text
  )
)

johniana <- taxon(
  "Symplocos johniana",
  "species",
  region = region,
  P(395),
  key_lead,
  C("Shrub to 5 m tall", habit, height("to 5 m")),
  C("Leaf margin plane to recurved", posture),
  C(
    "Lateral veins joining into a looped intramarginal vein",
    vein
  ),
  C(
    "Inflorescence a 1-flowered receme",
    "inflorescence | count | repeated in the text after the name"
  ),
  key_annotation,
  C("Shrub less than 5 m tall", "habit | size | repeats the key lead"),
  C("Twigs sometimes obscurely zigzag", twig_form),
  C(
    "young parts striate, with striation obscured by more or less dense, oblique to patent rusty hirsute tomentum",
    twigs_hairy("hirsute", em = young),
    twig_surface
  ),
  C("older parts glabrescent", twig_glabrescent),
  C("Leaves spirally or alternately arranged", arranged, alternate),
  C("chartaceous to thin-coriaceous", texture),
  C(
    "glabrous above, rather densely appressed to patent pilose below, or only midrib and veins hairy",
    leaf_hairy("pilose")
  ),
  C("drying warm-brown to olive-brown", dried),
  C(
    "blade ovate, 1.2--7 x 0.6--3.5 cm",
    blade("1.2--7 x 0.6--3.5 cm")
  ),
  C("base rounded to cordate", base),
  C(
    "margin plane to recurved, with coarse, sharp teeth on at least some leaves",
    posture,
    k("leaf_margin", "teeth", "toothed")
  ),
  C(
    "apex acuminate to attenuate, acumen c. 1 cm long, often curved",
    k("leaf_apex_shape", "acuminate", "acuminate"),
    acumen
  ),
  C(
    "midrib deeply, finely channelled above, pilose towards base",
    midrib,
    "midrib | indumentum"
  ),
  C(
    "lateral veins 3--6(--8) pairs, curved from the base, usually markedly impressed above",
    side_veins,
    side_vein_course
  ),
  C("joining into a looped intramarginal vein", vein),
  C(
    "intercostal venation lax, more or less transverse to lateral veins, reticulations fine, close",
    net_veins
  ),
  C(
    "petiole 1--3 mm long, terete, indumentum as twig",
    petiole("1--3 mm"),
    petiole_form,
    petiole_hairs
  ),
  C(
    "Inflorescence a 1-flowered raceme",
    inflorescence,
    flowers("1")
  ),
  C(
    "axis to 4 mm long at anthesis, rusty pilose",
    axis_length("to 4 mm"),
    axis_hairs
  ),
  C(
    "bracts and bracteoles persistent or not in fruit, loosely appressed rusty hirsute",
    bract_kept,
    bract_hairs
  ),
  C("Flowers with pedicel c. 1 mm long", pedicel("c. 1 mm")),
  C(
    "calyx rusty long-pilose, ciliate, with lobes to 1.5 mm long",
    calyx_lobe("to 1.5 mm"),
    calyx_form
  ),
  C(
    "corolla white when fresh, c. 5 mm long",
    flower_colour,
    corolla("c. 5 mm")
  ),
  P(397),
  C("stamens 60--90", stamens("60--90")),
  C("disk stellate, densely hirsute", disk),
  C(
    "ovary c. 1 mm high, somewhat obscured by bracteoles and rusty long pilose tomentum",
    ovary("c. 1 mm"),
    ovary_hairs
  ),
  C("style glabrous, c. 6 mm long", style("c. 6 mm"), style_hairs),
  C(
    "Fruits cylindrical-obovoid, slightly curved or narrowly flask-shaped, c. 1.3 x 0.4 cm",
    fruit_shape,
    fruit("c. 1.3 x 0.4 cm"),
    "fruit | shape | flask-shaped"
  ),
  C(
    "short-hairy, brilliant dark shiny blue when ripe",
    fruit_hairy("hairy"),
    k("fruit_colour", "dark_blue", "blue"),
    k("fruit_surface_reflectivity", "shiny", "shiny")
  ),
  C("with erect calyx lobes", fruit_calyx),
  C(
    "Endemic in Borneo. In Sabah, known from Mt. Kinabalu in Ranau district and G. Lotung in Kinabatangan district (e.g., Clemens 28795, RSNB 4953, SAN 76486, SAN 83258, and SPN 5168) and in Sarawak, from Batu Lawi, Marudi district (e.g., S 50549 and S 50904). Also occurring in E Kalimantan on G. Kemul, W Kutei (e.g., Endert 3933). In lower to upper montane forests at 1400--2500 m altitude, in the crevices of granite rocks in damp, shady places.",
    text
  )
)

own <- bind_rows(
  symplocos,
  adenophylla,
  anomala,
  borneensis,
  brachybotrys,
  buxifolia,
  buxifolioides,
  celastrifolia,
  cerasifolia,
  cochinchinensis,
  colombonensis,
  costatifructa,
  crassipes,
  deflexa,
  fasciculata,
  gambliana,
  goodeniacea,
  henschelii,
  iliaspaiensis,
  johniana,
  laeteviridis,
  leochaii,
  odoratissima,
  ophirensis,
  hirtistylis,
  polyandra,
  rubiginosa,
  trichomarginalis,
  tricoccata,
  zizyphoides
)

sections <- read_csv(
  file.path(raw_dir, "section_text.csv"),
  col_types = "ccic"
)
in_variety_key <- sections |>
  filter(source_section == "Infraspecific annotation") |>
  transmute(
    block = taxon_name,
    rank = "variety",
    status = "infraspecific annotation",
    flag = sprintf(
      paste(
        "Described only in the key to varieties (p. %d); the full description",
        "is that of the species. Text kept unmapped, no trait scored."
      ),
      printed_page
    )
  )
# Key lead (number in the key to species, page) of the five species described
# only there.
in_species_key <- c(
  "Symplocos brachybotrys" = "3, p. 391",
  "Symplocos gambliana" = "7, p. 392",
  "Symplocos leochaii" = "14, p. 393",
  "Symplocos trichomarginalis" = "27, p. 395",
  "Symplocos johniana" = "28, pp. 395 and 397"
)
flags <- bind_rows(
  tibble(
    block = "Symplocaceae",
    rank = "family",
    status = "accepted",
    flag = "Monogeneric family: no family description."
  ),
  distinct(own, block, rank) |>
    mutate(
      status = if_else(
        block %in% names(in_species_key),
        "described in key",
        "accepted"
      ),
      flag = case_when(
        block %in% names(in_species_key) ~ sprintf(
          paste(
            "Described only in the key to Symplocos species (lead %s); its",
            "key lead and the text after the name are scored."
          ),
          in_species_key[block]
        ),
        block == "Symplocos cerasifolia" ~ paste(
          "The Notes (p. 404) say that only var. cerasifolia occurs in the",
          "region; the account has no heading for it, so it is filed at",
          "species rank."
        ),
        block == "Symplocos pendula var. hirtistylis" ~ paste(
          "The only variety of S. pendula in the region; the description",
          "(p. 425) is scored at its rank."
        )
      )
    ),
  tibble(
    block = "Symplocos pendula",
    rank = "species",
    status = "accepted",
    flag = "No description of its own; see var. hirtistylis."
  ),
  in_variety_key
) |>
  arrange(
    match(rank, c("family", "genus"), nomatch = 3L),
    word(block, 1, pmin(2L, str_count(block, " ") + 1L)),
    str_count(block, " ")
  )

# ---- section paragraphs, copy-down, output -----------------------------------
sections <- sections |>
  transmute(
    block = taxon_name,
    population_region = if_else(
      flags$rank[match(block, flags$block)] %in% c("family", "genus"),
      NA_character_,
      region
    ),
    trait = NA_character_,
    trait_value_raw = text,
    value_type = "mode",
    source_section,
    printed_page,
    notes = flora_unmapped_note(
      "section",
      "text",
      str_to_lower(source_section)
    )
  )
stopifnot(all(sections$block %in% flags$block))

members <- own |>
  distinct(block, rank) |>
  filter(rank %notin% c("family", "genus")) |>
  mutate(
    genus = word(block, 1),
    group = NA_character_,
    species = word(block, 1, 2)
  )
with_pages <- mutate(own, pdf_page = printed_page - page_offset)
copied <- flora_copy_down(
  filter(
    with_pages,
    rank %in% c("family", "genus"),
    source_section == "Description"
  ),
  filter(with_pages, rank %notin% c("family", "genus")),
  members
)
message("Not copied down:")
print(attr(copied, "rejected"), n = 50)
fruits_unknown <- c("Symplocos borneensis", "Symplocos gambliana")
copied <- copied |>
  filter(!(block %in% fruits_unknown & str_detect(trait, "^(fruit|seed)")))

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
  flora_copy_genus_facts(members$block) |>
  flora_merge_duplicate_keys() |>
  flora_drop_redundant_ranks() |>
  mutate(taxon_name = factor(taxon_name, levels = flags$block)) |>
  arrange(taxon_name, printed_page) |>
  mutate(taxon_name = as.character(taxon_name)) |>
  flora_finalise(traits)
stopifnot(all(na.omit(out$trait) %in% names(traits)))
write_csv(out, file.path(raw_dir, "trait_data.csv"), na = "")
write_csv(
  flora_unmapped_summary(out),
  file.path(raw_dir, "unmapped_terms.csv"),
  na = ""
)

flags |>
  left_join(
    out |>
      filter(!is.na(trait)) |>
      count(taxon_name, name = "n_mapped_rows"),
    by = join_by(block == taxon_name)
  ) |>
  transmute(
    taxon_name = block,
    taxon_rank = rank,
    status,
    n_mapped_rows = coalesce(n_mapped_rows, 0L),
    flag
  ) |>
  write_csv(file.path(raw_dir, "taxon_flags.csv"), na = "")
