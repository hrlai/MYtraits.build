# Scoring rules for flora descriptions

These rules decide how a clause of a flora description becomes a trait
value, a mapped row, or an unmapped row. They are step 4 of the
[`SKILL.md`](../SKILL.md) workflow, kept here so botanists and curators can
read them without the agent procedure. The commands are in the
[README](../README.md).

How to read a rule:

- **(user, date)**: the project owner decided it.
- **provisional (`<ID>` question N)**: the current treatment, awaiting an
  answer to question N in `data/<ID>/metadata.yml`. The open questions are
  ranked for reviewers in `inst/notes/flora_questions/questions.md`.
- A dataset ID alone (`Coode_2018`) names the family that showed the case.
- "Step N" is a workflow step in `SKILL.md`. Standing rules (such as
  "Regions") are the owner's decisions in `SKILL.md`, "Standing rules (user
  decisions)"; they apply before any rule here.

Rules that are not about one clause stay in `SKILL.md`: when family and
genus values are copied down to species (step 5), the format of an unmapped
row (step 6), and the undecided cases ("Open questions for the user").

## Reading a clause

- **Clause subject owns the character.** "Twigs with hairy terminal buds": the
  hairs are on the buds. "Capsules yellowish, inside of valves red": only the
  first colour is the fruit colour. "Seeds enclosed in a red arillode": not
  seed colour. "Beginning to flower at 4.5 m tall" is not plant height.
  "Pedicels 1--3 cm long (elongating to 5 cm in fruit)": the aside is separate.
  "Fruits (immature) ellipsoid, 2--3.5 cm long" is not the mature fruit:
  keep its size and shape unmapped (Prance_2012, Atuna penangiana).
  "Flowers with receptacle turbinate-campanulate, 4--10 mm long": the length
  is the receptacle's (hypanthium), not `flower_length`; score
  `flower_length` only when the flower itself is measured ("Flowers c. 2 mm
  long"; Prance_1995).
  A size chunk with no organ label of its own belongs to the clause before
  it: in "Fruits ..., hairs rusty brown, powdery, 0.1--0.3 mm long" and
  "leaf bud ..., hairs appressed, 0.1 mm long" the length is the hairs',
  not the fruit's or bud's. Do not score an unlabelled number that follows
  a hair, stalk, base or apex clause in the same piece (DeWilde_2018:
  Myristica fruits and leaf buds, 25 false sizes before the fix). The same
  holds for an inflorescence axis "with long ... hairs, 1--4 mm long"
  (Nooteboom_2010, S. crassipes).
- **Comparisons.** In any section, drop sentences and clauses that compare
  taxa ("differs from ...", "similar to ...", "unlike ...") or name another
  binomial before scoring, so another taxon's characters are not attributed
  to this one. Keep them as unmapped rows.
- **Labelled runs.** In "base attenuate, sometimes rounded, margin entire,
  apex ...", unlabelled alternatives belong to the last label until the next
  label or measurement (Lim_2010). TFSS often puts the label last ("rounded,
  subcordate or subcuneate at base, acuminate at apex"): the unlabelled
  alternatives before an "at base" or "at apex" chunk belong to it
  (Prance_1995). Carry a label only over alternatives of its own
  character. In fruit, calyx and corolla pieces "apex" names one chunk:
  "Fruits globose, ..., apex depressed, smooth, glabrous" puts smooth and
  glabrous on the fruit, not its apex, while a "tube" or "lobes" label
  carries on after it ("lobes elliptic, 3--4 x 2--3 mm, apex acute, densely
  hairy outside"). Carrying "apex" left 43 fruit surfaces and most ripe
  fruit colours unmapped (DeKok_2023). Some TFSS leaf sentences put the
  blade in an unlabelled piece after the texture piece ("Leaves
  chartaceous, upper surface ..., lower surface ...; elliptic to oblong,
  12--32 x 4--13 cm, base rounded"): read an unlabelled later piece of the
  leaf sentence as the blade, or its shape is lost (DeWilde_2000, 104
  species).
- **Comma lists of alternatives.** "Twigs glabrous, pubescent or
  tomentose" lists three states of one character; the first chunk is not a
  state of its own. A chunk parser scores it as glabrous unless it checks
  the piece: score one chunk only when no other chunk of the piece gives
  an alternative for the same character, or when each later alternative
  carries a commonness word ("Twigs appressed long-hairy, rarely
  glabrous"). Otherwise keep the piece unmapped (Nooteboom_2010: 3 false
  "glabrous" twigs before the fix).
- **Adjacent organs.** Parse explicit organ shifts; young and mature bark
  separately; seed cones under fruit traits with `entity_measured = seed cone`
  (confirm per family, see Lim_2010 question 3). A compound fruiting head is
  not a fruit: the Casuarinaceae cone (Pungga_1996), the Pandanaceae and
  Artocarpus syncarp and the Ficus fig (syconium) stay unmapped, and the
  fruitlet (samara, drupe, berry, achene) is the fruit. Provisional
  (Beentje_2023 questions 1 and 2; Kochummen_2000 question 1): ripe syncarp
  or syconium colour ("Syconia ... ripening orange to red") ->
  `fruit_colour` with `entity_measured = syncarp` or `syconium`; syncarp and
  syconium sizes stay unmapped; a phalange of fused drupes -> `fruit_length`
  / `fruit_width` with `entity_measured = phalange`.
  An apocarpous fruit of free, often stalked monocarps (Annonaceae) is
  scored on the monocarp: size, ripe colour, indumentum, wall thickness and
  seeds per monocarp (`seeds_per_fruit`) with `entity_measured = monocarp`;
  the number of monocarps and the monocarp stipe stay unmapped
  (provisional, Turner_2014 question 1). Free follicles from one flower
  (Sterculia, Scaphium) and the free samaroid carpels of Heritiera are
  scored the same way, with `entity_measured = follicle` or `fruit carpel`;
  "samaroid" gives `fruit_type = samara`, and the nut and wing of a samaroid
  carpel stay unmapped (provisional, Wilkie_2011 question 1).
- **Parentheses.** Drop non-extreme asides before splitting
  (`flora_drop_asides()`); never split on a comma inside parentheses. Keep each
  dropped aside as an unmapped row. FPM genus descriptions put states from
  outside the region in `(elsewhere ...)` asides ("lamina lower surface glabrous
  (elsewhere with an arachnoid indumentum)"); they are out of scope (Regions
  rule), so never score them (Prance_2012, Maranthes and Parinari). An
  out-of-region aside can also introduce the next word: in "yellowish or (in New
  Guinea) bright red" (Endocomia, DeWilde_2018) dropping the aside alone leaves
  "yellowish or bright red", so drop the alternative it governs with it. An
  aside that is a rarer state ("Fruit a fleshy drupe (rarely dry)") is a
  commonness alternative: rewrite it as ", rarely dry" first. After the first
  run, read all unmapped asides: "pale yellow (rarely white)" (*Operculina
  riedeliana*, Staples_2015 p. 187) had lost its white. The shared step now
  reads "(rarely ...)" as an alternative; a plain "(or white)" is still dropped,
  so check the notes for it: the white cultivar of *Ipomoea quamoclit* (p. 160)
  "has not been seen in Peninsular Malaysia" (Regions). Count "(" and
  ")" in every Description paragraph first: a missing ")" makes the rest of the
  paragraph one aside, and nothing after it is split or scored. Repair it in
  `source_fixes.csv` (Beentje_2023: P. klossii p. 193, Pandanus genus p. 169).
- **Hedges** (user, 2027-01-02, as in AusTraits). In new floras a hedged claim
  about a taxon ("probably bird-pollinated") is scored, with the hedge word in
  `scoring_certainty` (`probably`), so that users can filter it out. The parsers
  skip hedged clauses: add the row by hand in `raw/manual_rows.csv`, with that
  extra column. Never copy a hedged value to other taxa. Do not score a hedge
  about the cause, or one with no value. `flora_hedge_re` catches common words,
  not every hedge; inspect wording such as "suggest" and "more-or-less" too.
  Older datasets leave hedged claims unmapped: change them when next edited.
  A query inside an extreme ("2--4(--?5) cm") hedges only the extreme: score
  the typical range and drop the extreme (provisional, Beentje_2023
  question 11).
- **Ambiguous sentences.** "glossy above, sparsely minutely pubescent,
  subglabrous beneath": score one reading, flag it.

## Numbers and commonness

- **Numbers.** A range is minimum + maximum, a single or "c." value is a mean,
  "c. a--b" and "to a--b" are minimum a + maximum b, "to X" is a maximum
  (`flora_num_rows()`; Hughes_2013 "to 10--15 m tall" was a maximum of 10 before
  2026-10, and "c. a--b" a mean of a before 2026-12). A hyphen between digits
  reads as a range dash (`flora_norm()`). Missing units (Coode_2018 *E. fraseri*
  lamina "14--18.5 x (7--)9--12") go in `source_fixes.csv` with the page. A
  habit height may lack "tall" or "high" ("Tree to 20 m, usually smaller",
  Prance_1995 p. 158): on the first habit chunk only, match the number with
  "(tall|high)" optional, not required.
  A size printed as the average then the range in brackets ("c. 40 x
  11(18--45 x 6--16) cm", "c. 12(6--20) mm"; the Syzygium genus notes say
  so, Ashton_2011 p. 130) is the average as a mean on a `usually` row and
  the range on `extreme_range` rows, as `tri()`: rewrite it to "(18--)c.
  40(--45) x (6--)c. 11(--16) cm" before parsing (provisional, Ashton_2011
  question 1).
  Check which noun a flower count belongs to: "male inflorescences with 1(--3)
  short raceme(s) with the flowers crowded" (*Scopellaria*, DeWilde_2012 p. 116)
  counts racemes, so it is not `flowers_per_inflorescence`.
- **Dimension pairs `L x W`.** First dimension is length (state the assumption
  in a metadata question). Score the length trait; if no width trait exists,
  write the width as an unmapped row ("candidate flower_sepal_width").
- **Commonness rows.** Any commonness word splits the trait into rows (`usually`
  for the unqualified value, or blank when the other state is the commoner one
  and none is rarer: "shrub or tree, or more often epiphytic", Andrews_2002 p.
  23; "terminal but mostly axillary", Ashton_2011). Several equal-weight values
  stay in one space-delimited cell in text order. Parenthetical extremes
  `(a--)b--c(--d)` go on `extreme_range` rows with the typical range on
  `usually` rows (`flora_hand()`: `ext()`; `tri()` is for a typical mean,
  `rng()` for a plain range). `commonness_qualifier` holds the printed
  commonness word in lower case (`less commonly`, not a near-synonym such as
  `less often`). The parser's word list is `flora_qual_words` in
  `flora_parse.R`. Add a new printed word there rather than recoding it to an
  existing word. The context has no fixed level list. Hand rows may use a
  printed word the list lacks (Kiew_2010: `most`, `a few`, `predominately`). Add
  such a word to the list only when a parser meets it: broad words such as
  `most` also match "at most".
- **Dictionary row order is priority.** Within a trait, `flora_score_cat()`
  tries rows from top to bottom, and each match blanks out the text it used.
  A general row therefore claims text inside compound or prefixed words
  (`acute` in `rounded-acute`) before a later row sees it. Insert the specific
  row **above** the general one; do not append it. If a specific term has no
  level, give it a blank `level` so it only blocks the general row. Use `\b`
  in new general rows; a "sub" prefix needs no lookbehind (**"Sub" terms**,
  below). The same holds for word lists a build script tests itself: an
  unbounded colour list matched "red" in "fissured" and "covered", so 26 bark
  textures went unscored (DeKok_2023); wrap such lists in `\b(...)\b`.

## Organs and mapping misfits

- **Organ vocabulary.** Trees: bole, buttresses, stilt roots, bark, twigs,
  buds, stipules, domatia, racemes, stamens, staminodes, stones. Conifers:
  pollen cones, seed cones, sporophylls, cone scales, wings. Ferns: see the
  fern note below. Leafless photosynthetic shoots (Casuarinaceae
  "needle-shaped twigs"): score `plant_photosynthetic_organ = cladode`, and put
  the segment (internode or article) length and thickness in `leaf_length` and
  `leaf_width` with `entity_measured = cladode`. Do not put scale-leaf size in
  leaf traits, and do not score `leaf_length_type` (Pungga_1996).
  Fagaceae: the acorn or nut is the fruit; the cupule that holds it is not,
  and has no trait (Soepadmo_2000 question 3).
- **Unisexual flowers.** Male and female flowers as `entity_measured`;
  staminode lengths are not fertile-stamen lengths (Coode_2018 question 1).
- **Trunk and stem heights** (provisional, Beentje_2023 question 5). A
  height printed for the trunk or stem rather than the plant ("Shrubs.
  Trunk to 2--3 m tall", "Shrubs with stems 30--60 cm tall") is
  `plant_height` with `entity_measured = trunk` or `stem`, as for tree
  ferns.
- **Trunk diameters** (user, 2027-01-01; Bramley_2022 question 8). A trunk,
  bole or stem diameter with no height of measurement ("bole to 65 cm diam.",
  "fluted bole to 1.2 m diam.") is `stem_diameter`, as in the AusTraits sister
  skill, with a note that no height is stated. Use
  `plant_diameter_breast_height` only when the text prints "dbh" or "breast
  height" ("bole to 35 cm dbh", *Callicarpa pentandra*). Diameters of climbing
  stems and herbs are not scored. `flora_finalise()` writes the note. Look for
  "dbh" in the source text, not in `trait_value_raw`, which often holds the
  number only (DeKok_2023, where every bole is "dbh").
- **Trunk diameter after a maximum or a range of heights** (user, 2027-01-02).
  In "Tree to 20 m tall, 50 cm diameter" and "Tree 10--20 m tall, 50 cm
  diameter" the 50 cm is a maximum, also as "c. 50 cm". A diameter range keeps
  its two ends ("30--60 cm diameter"). After one exact height ("Tree 15 m tall,
  50 cm diameter") it stays a mean. AusTraits has no rule for it. About 290
  rows of older datasets still hold a mean (#410).
- **Mapping misfits** (record every one as a metadata question):
  `spirally arranged` -> `leaf_arrangement: spiral`; `rugose` -> `rough`; fruit,
  seed or bud "diameter" -> `fruit_width` / `seed_width` / `bud_width` (user,
  2026-10-30, globose organs included); corolla length -> `flower_length` with
  `entity_measured = corolla`, only when the flower itself is not measured
  (user, 2026-10-30); corolla tube length -> `flower_tube_length` with
  `entity_measured = corolla tube` (user, 2026-12-27; it was `flower_length`).
  The lobes of a gamopetalous corolla measured apart from its tube ("tube c. 4
  mm long, lobes 4, elliptic, 2--2.5 x 0.8--1.2 mm") -> lobe length as
  `flower_corolla_lobe_length` (in `traits.yml` since 2026-12-02; it replaced
  `flower_petal_length` here, DeKok_2023 question 4), with
  `entity_measured = corolla lobe` (`<sex> flower corolla lobe`). Lobe width has
  no corolla-lobe trait: `flower_petal_width` with the same `entity_measured`
  (provisional, Chai_2002 question 3); `actinomorphic` ->
  `actinomorphic_general`; ovary locules -> carpels (one locule per carpel) only
  when placentation is axile or not stated. A 1-locular ovary with parietal
  placentation has several fused carpels: count stigma lobes, placentas or fruit
  valves when the text gives them, otherwise leave carpels unscored
  (CampbellGasis_1996). In Lamiaceae a false wall splits each carpel, so the
  locules are not counted as carpels (provisional, Bramley_2011 question 4).
  Provisional (Cheek_2012 question 4): tepal length of a flower with one
  perianth whorl and no petals -> `flower_sepal_length`. Provisional
  (Saunders_1995 question 1): a perianth of many parts that is "not
  differentiated into sepals and petals" (*Illicium*) -> `flower_tepal_length`
  and `flower_tepal_width`; name the outermost, largest or innermost tepals in
  `entity_measured`. Capsule valve length ("Fruits: valves 25--29 x 2.2--2 mm")
  -> `fruit_length`; tepal colour -> `flower_colour`. Soepadmo_2000 applies the
  tepal rule to perianth lobes and asks again (question 1). Provisional
  (Prance_2012 questions 2, 3 and 7): receptacle tube (hypanthium) length ->
  `flower_tube_length` with `entity_measured = receptacle tube`; mesocarp
  thickness -> `fruit_wall_thickness` with `entity_measured = mesocarp`
  (endocarp unmapped); a printed leaf "(index 1.7--2.7)" ->
  `leaf_length_to_width_ratio`, unit `{dimensionless}`. Provisional
  (Soepadmo_2000 question 10): "lateral veins ..., forming an angle of 40--60
  degrees with the midrib" -> `leaf_secondary_vein_angle` (unit `deg`); vein
  number has no trait. Provisional (Ashton_2004 questions 1--5): a winged fruit
  whose wings are the persistent calyx lobes (Dipterocarpaceae) is measured on
  the nut: "Nuts ovoid, to 3 x 2 cm" -> `fruit_length` / `fruit_width` with
  `entity_measured = nut`; wing (calyx lobe) sizes stay unmapped as a candidate
  trait. A named connectival appendage ->
  `flower_anther_connective_extension = present_general`. Inflorescence "rachis
  to 8 cm long" -> `inflorescence_length` with
  `entity_measured = inflorescence rachis`; an "axis 2--6 cm long" the same way
  with `entity_measured = inflorescence axis`, but not an axis length "in fruit"
  (Nooteboom_2010 question 4). Leaf (terminal) and flower bud sizes ->
  `bud_length` / `bud_width` with `entity_measured = leaf bud` or `flower bud`;
  resting buds in the leaf axils with `entity_measured = axillary bud`
  (DeWilde_2007 question 3). Petals measured one by one ("the longest one 9--14
  mm long", "keel 6--7 mm long") -> `flower_petal_length` with
  `entity_measured = longest petal`, `keel`; two sepal whorls the same way
  (DeWilde_2007 question 2). Crown shape ("crown hemispherical, dense") ->
  `plant_canopy_form`. Provisional (DeWilde_2018 questions 3--7): fused anthers
  of a synandrium ("synandrium ... with 2--6 completely fused anthers", "anthers
  7--11") -> `flower_fertile_stamens_count`, one stamen per anther; anther
  locule counts stay unmapped. Provisional (DeWilde_2018_2 question 3): "corolla
  40--70 mm in diameter" -> `flower_diameter` with `entity_measured = corolla`,
  as in AusTraits. Perianth lobes of a gamophyllous, one-whorled perianth
  ("lobes 3 or 4", "perianth 3-lobed") -> `flower_perianth_merism`. Provisional
  (Yao_2015 question 1): in a pipevine flower the whole perianth ->
  `flower_length` and `flower_diameter`, the lobes of *Thottea* -> sepal sizes
  with `entity_measured = perianth lobe`, the tube of *Aristolochia* ->
  `flower_tube_length`; the swollen chamber (utricle), its stalk and the limb
  lobes stay unmapped. Provisional (Ng_2002 questions 2--4): calyx lobe or tooth
  number of a male or female flower ("calyx divided into 4 lobes") ->
  `flower_perianth_merism` with `entity_measured = male flower` or
  `female flower`; a corolla length "in bud" is not `flower_length`. Provisional
  (Mabberley_2007 questions 3 and 7): petal or corolla lobe number of a
  polypetalous or shallowly lobed corolla ("petals 5", "corolla ... divided into
  5 lobes") -> `flower_perianth_merism`, calyx lobe number then unmapped;
  anthers of a staminal tube ("anthers 8--10") ->
  `flower_fertile_stamens_count`, one stamen per anther, antherodes not counted.
  `leaf_intramarginal_vein` follows the treatment's own key where it defines the
  term: lateral veins "joining to form an intramarginal vein" -> present (with
  `leaf_intramarginal_vein_position` from "close to" or "at a distance from" the
  margin), "(arching and) diminishing toward the margin" -> absent;
  "intramarginal vein-loops" and hedged statements stay unmapped. "not
  subglaucous below" -> `leaf_glaucousness = not_glaucous`. The closed bud of a
  unisexual flower that opens by splitting ("bud ... 1.5--1.6 mm long") ->
  `bud_length` / `bud_width` with `entity_measured = male flower bud` or
  `female flower bud`, as for Ashton_2004. Any stated aril ->
  `dispersal_appendage = aril`; aril colour has no trait. Pericarp thickness ->
  `fruit_wall_thickness`. A perianth colour after an "inside" clause ("inside
  glabrous, greenish creamy") stays unmapped: its surface is unclear. A calyx
  printed as a whole and by its lobes ("calyx glabrous, 1.5--2.5 mm long, lobes
  1--1.5 mm long", or by tube and lobes) -> calyx lobe length as
  `flower_sepal_length` with `entity_measured = calyx lobe`
  (`<sex> flower calyx lobe` in unisexual flowers); the whole calyx or tube
  length stays unmapped (Nooteboom_2010 question 2; confirmed by DeKok_2023, 164
  rows). Provisional (Nooteboom_2010 question 8): the hypanthium enclosing an
  inferior ovary ("hypanthium ... 1--1.5 mm high, completely covering the
  fruit", Symplocaceae) stays unmapped; it is not the free receptacle tube of
  Prance_2012. Provisional (Turner_2014 questions 4, 6 and 7): petal whorls
  described apart ("outer petals ...; inner petals ...") ->
  `flower_petal_length` and `flower_colour` with
  `entity_measured = outer petals` or `inner petals`; fruiting pedicels stay
  unmapped (flower pedicels -> `pedicel_length`); seed "c. 4 mm thick" ->
  `seed_height` (the shortest dimension), seed diameter -> `seed_width`.
  Provisional (Hou_2000 questions 1 and 2): compound leaves. The leaf sentence
  is the whole leaf: "Leaves 10--14 cm long" -> `leaf_length` with
  `entity_measured = compound leaf`; "each with 3--5 pairs of leaflets"
  (paripinnate) -> `leaflet_count` with `unit = pairs`, as for fern pinna pairs;
  "each with 2--4 leaflets" -> `leaflet_count` `{count}`; "(0--)1--4 pairs"
  includes leaves with one leaflet, but the trait starts at 1, so leave the 0
  out and keep "one leaflet" unmapped (*Weinmannia*, Chung_2007 p. 4); bipinnate
  "pinnae 5--9 pairs" and "Leaflets 6--16 pairs per pinna" -> `leaflet_count`
  with `entity_measured = pinnae` / `leaflets per pinna`. The "Leaflets ..."
  sentence is the leaflet: shape, base, apex and hairs on the leaf traits with
  `entity_measured = leaflet`, size on `leaflet_length` / `leaflet_width`. The
  same holds for a "blades" piece inside the leaf sentence of a compound leaf.
  Lateral leaflets "on each side of rachis" ("lateral leaflets 9--12(--17) on
  each side of rachis") -> `leaflet_count` with `unit = pairs` and
  `entity_measured = lateral leaflets`; the terminal leaflet of an imparipinnate
  leaf is not counted (provisional, Mabberley_2007 question 1). "petiole and
  rachis" together is not `petiole_length`. Petiole thickness ("petiole 0.6--1.5
  cm long, 0.1--0.3 cm thick") -> `petiole_width`, as the petiole is terete
  (Coode_2018, Kochummen_1995, DeWilde_2000). A size "including the wing" is
  scored with a note (Hou_2000 question 4). A Leguminosae subfamily treatment is
  the family rank: `taxon_rank = subfamily`, scored `inferred_from_family`
  (Hou_2000 question 7). Provisional (Prance_1995 question 2): leaves "with
  stomatal crypts" -> `leaf_stomatal_position = encrypted`; "without stomatal
  crypts" has no level and stays unmapped. Provisional (Chai_2002 questions 1
  and 2): stipule sizes ("Stipules lanceolate, c. 1.5 x 1 mm") ->
  `leaf_stipule_length` / `leaf_stipule_width`, "Stipules absent" ->
  `leaf_stipule_presence = stipule_absent` and a described stipule ->
  `stipule_present` (alternatives such as "present or absent" not scored); sepal
  whorls described apart ("outer sepals ..., inner sepals ...") ->
  `flower_sepal_length` / `_width` with `entity_measured = outer sepals` or
  `inner sepals`, as the petal whorls of Turner_2014; "sepals long-triangular,
  10--15 mm long, 2--3 mm wide at base" -> `flower_sepal_width` (or
  `flower_petal_width`) with the note "Width at the base." (Berhaman_1995_2,
  DeWilde_2012). Provisional (Ashton_2011 question 7): twig cross-section
  ("round in cross-section", "4-angled", "narrowly 4-winged") -> `stem_shape`
  (terete, angular, winged, flattened) with `entity_measured = twigs`; the
  dictionary rows block "hardly winged"; "4-ribbed" stays unmapped. Provisional
  (Pinard_2002 questions 5 and 6): leaves "tufted at ends of twigs" ->
  `leaf_arrangement = clustered` and seeds "deeply fissured" ->
  `seed_surface_texture = grooved`; both terms stay in that dataset's script,
  not in the dictionary.
- **Petal fusion is not perianth fusion** (user, 2026-12-26, #290). "Petals
  free" -> `flower_petal_fusion = free`; petals "united", "connate" or
  "joined", also only at the base -> `connate`. "Sepals free" and wording for
  the whole perianth stay with `flower_perianth_fusion_categorical`. Petals
  joined to stamens or hypanthium are not scored here.
- **Leaf hairs per surface** (user, 2026-11-02; Soepadmo_2000 question 6,
  Kochummen_1995, Prance_1995). "glabrous above, tomentose below" ->
  `leaf_hairs_adult_leaves = hairy`; glabrous only when both surfaces are;
  not scored when a surface is glabrescent. Hairs confined to stomatal
  crypts or cavities ("stomatal crypts filled with grey lanate pubescence
  beneath", Parinari) do not make a surface hairy: leave that surface
  unscored and the clause unmapped.
- **Hairs on the midrib or veins only** (user, 2026-12-28; #295). "glabrous
  except for the hairy midrib" -> `leaf_hairs_adult_leaves = hairy`, with a note
  naming the part: "Hairs stated on the midrib." (or "the veins", "the midrib
  and veins"). Side veins count like the midrib. Not scored: alternatives and
  qualified states ("glabrous or hairy on midrib", "sometimes hairy on veins"),
  young leaves, and hairs in the vein axils (domatia).
- **Glabrescent** ("becoming glabrous") describes a change with age, not a
  state: never score it, keep it unmapped (user decision, 2026-10, Jutta_2012).
  The shared dictionary blocks it for leaf, stem and fruit hairs. Coode_2018
  scored it as glabrous on 5 rows with its own parser; do not follow that.
- **Compound colours and shapes score every word.** Score each colour word in
  text order: "greyish brown" -> `grey brown`, "reddish brown" -> `red brown`,
  "greyish to reddish brown" -> `grey red brown`. Use a single level only when
  the trait has one for the compound (bark `brown_light`, `brown_dark`). A
  hyphenated or "X to Y" shape scores both levels: "rounded-acute" -> `rounded
  acute`. This matches Adema_1996 and Kochummen_1995; the AusTraits fact-sheet
  extractions instead scored only the head colour of a hyphenated compound.
  Exception (user, 2026-11-02): "greenish white" and "yellowish white" flower
  colours are white only (`white_cream`); a blank seed row above the white
  row blocks the green or yellow word.
- **Detailed flower colour** (#270). `flora_finalise()` adds a
  `flower_colour_detailed` row after each `flower_colour` row, scored from
  the same colour terms with the shared dictionary (cream -> `cream`, not
  `white_cream`). Do not score it in a build script. A new colour word needs
  a row for both traits.
- **"Sub" terms** (user, 2026-12-08, #270; the AusTraits sister rule). A
  "sub" term ("nearly") takes the trait's own sub- level if it has one
  (`subshrub`, `subglaucous`), else its semi- level (`semi_deciduous`), else
  the base level: subopposite -> `opposite`, subcordate -> `cordate`,
  subglabrous -> `glabrous`. The source word stays in `trait_value`, and the
  clause reaches the database as the row's measurement remark
  ([`SKILL.md`](../SKILL.md) step 10), so "rarely subopposite" stays apart
  from "usually opposite" (#273); add no note. Not resolved: the scored
  value still loses the "sub" until AusTraits decides on sub- levels (#282).
  `flora_score_cat()` does this itself: a term no dictionary row matches is
  scored again with its "sub" prefix masked (`flora_sub_re`). Add a row
  only for an own sub- or semi- level, above the base row. Words where "sub"
  does not mean "nearly" (subulate, suberose, subtending, subcanopy) are
  skipped by `flora_sub_re`; add a new one there. "Nearly entire" and
  "nearly globose" are not "sub" terms and stay unscored.
- **"Semi-evergreen"** (provisional, Noorsiha_1995 question 1) is
  `semi_deciduous`: the crown thins but is not bare (*Acer laurinum*, p. 3).
- **Colour markings and tinges are not the colour** (user, 2026-10-30). Score
  only the ground colour. Stripes, spots, blotches, veins, "-tinged",
  "suffused", "flushed" and part-of-organ colours ("basally reddish", "red
  at the tip") stay in `trait_value_raw` and an unmapped row.
  Colours of dried specimens ("drying black", "grey-brown when dry") are
  herbarium colours, not the living colour: never score them for any
  organ. The "dry" label can be missing: check how the book prints fresh
  colours before scoring any. Where it labels the fresh ones ("light brown
  (blue when fresh)", *Xanthophyllum bicolor*, DeWilde_2007 p. 239), score
  only colours stated as fresh or ripe (provisional, DeWilde_2007 question
  1). Other dried states are not traits either: "dry pericarp 2--3 mm
  thick" (TFSS) gives the thickness, not `fruit_fleshiness = dry`; the
  dictionary blocks "dry pericarp", "when dry" and "drying" for that trait
  (DeWilde_2000, 115 false rows before the fix). The fruit colour is the
  ripe colour: "green ripening red" ->
  red (provisional, Turner_2014 question 2; DeWilde_2018 and
  Kochummen_1995 already drop the dried part).
- **Sizes of dried fruits** (provisional, Bramley_2022 question 7). A size or
  shape that the text labels as dried ("2--3 mm wide (on dry specimens)",
  *Callicarpa*, p. 20) is scored with a note when no fresh one is given.
  When both are printed (*Vitex gamosepala*, p. 197), score only the fresh one.
- **Nutlets and stones** (provisional, Bramley_2022 question 3). The four
  nutlets of a Labiatae fruit are parts of one fruit: `fruit_type =
  schizocarp`, sizes, colour and surface in the `fruit_*` traits with
  `entity_measured = nutlet`, and the number of one-seeded nutlets or pyrenes
  in `seeds_per_fruit`, with a note. The size of the calyx in fruit is not a
  fruit size.
- **Unarmed twigs** (provisional, DeKok_2023 question 3). "Twigs ...,
  without spines" -> `plant_physical_defence_structures = absent` with
  `entity_measured = twigs`; "unarmed" plants -> `absent` as in Hou_2000. A
  qualified higher-rank statement ("Twigs rarely with spines") is not
  scored.
- **Rosette** scores both `stem_growth_habit = rosette` and
  `leaf_arrangement = rosette` wherever either is described (user,
  2026-10-30).

## Flower heads (Compositae)

These rules follow the AusTraits dataset `ABRS_Asteraceae_2026`
(`traitecoevo/austraits.build`; maintainer, 2026-12-31, Beentje_2021 questions
1--4 and 8). A flower head (capitulum) looks like one flower but is a cluster
of small flowers (florets) inside a ring of bracts.

- **The head is the inflorescence, the floret is the flower.** Every species
  gets `inflorescence_type = head`. "Heads solitary, terminal" is
  `head terminal`, not `solitary`. How several heads are grouped ("in terminal
  corymbs") is a second row, with its position and
  `entity_measured = head cluster`.
- **Size of the head** -> `inflorescence_diameter` or `inflorescence_length`
  with `flower head`; size of the whole cluster -> the same traits with
  `head cluster` or `glomerule`. The stalk of a head ->
  `inflorescence_peduncle_length`, as measured in flower.
- **Bracts.** `flower_bract_length` and `flower_bract_width`, with
  `entity_measured` `phyllaries`, `outer phyllaries` or `inner phyllaries` for
  the bracts of the ring, `paleae` for the scales between the florets, and
  `inflorescence bracts` for the bracts of the cluster. Length or height of the
  involucre (the ring of phyllaries) -> `flower_involucre_height`; its diameter
  has no trait.
- **Florets.** Name the kind in `entity_measured` (`ray florets`,
  `disc florets`, `outer florets`, `inner florets`; blank when all are alike).
  Number per head -> `flowers_per_inflorescence`; the number of heads has no
  trait. Whole floret or corolla -> `flower_length`; tube ->
  `flower_tube_length`, unmapped below 1 mm, the smallest value the trait
  allows (question 6); lobes of tubular florets ->
  `flower_corolla_lobe_length`.
- **Rays and ligules.** The length and width of the strap are unmapped, as
  candidate traits `corolla_ligule_length` and `corolla_ligule_width`. They are
  not a corolla lobe or a petal. Its teeth are not `flower_perianth_merism`;
  count the lobes of radially symmetrical florets only.
- **Shape.** "Ligulate" -> `ligulate`, "tubular" -> `tubulate`, "narrowly
  infundibuliform" -> `funnelform`. "Filiform" outer florets have no level.
- **Sex.** Per kind of floret -> `flower_structural_sex_type`; neuter or
  sterile florets are unmapped. Score `sex_type` only when the flora states it
  for the plant ("dioecious"); do not work it out from the florets.
- **Length of the pappus** -> `flower_sepal_length` with
  `entity_measured = pappus`: the pappus is the calyx of a floret. Two rows of
  different length are `outer pappus` and `inner pappus`. When the size is that
  of the scales, awns or a cup, say so in the note.
- **Dispersal.** A pappus that stays on the achene ->
  `dispersal_appendage = pappus`. A pappus that is absent, "caducous",
  "deciduous" or only a rim -> `none`, unless the text gives another appendage
  (*Parthenium hysterophorus* p. 95, winged achenes). "Absent or of 2 awns" has
  both values. A pappus that is a crown, ring or cup is unmapped here. Its
  colour has no trait.
- **Achene** -> `fruit_type = achene` and the `fruit_*` traits; name
  `ray achenes` and `disc achenes` when they are measured apart.
- **No trait:** receptacle, style arms, anther tails and appendages, callus,
  number and series of phyllaries.
- **"Sp. agg."** (*Taraxacum* sp. agg. p. 123) is filed under its genus, with
  the printed name and page in the note. When the genus has its own
  description, keep the more exact value for each trait.
- An unlabelled size after a pappus, style or lobe clause belongs to that
  organ, and "outer" or "inner" can mean florets, phyllaries or pappus: carry
  the organ, not the word (*Vernonia cinerea* p. 131, *Synedrella nodiflora*
  p. 121).
- Read every number of every species after the first run. In Beentje_2021 the
  parser took a stalk "extending in fruit to 37 mm" for the head, and
  "achenes with pappus to 6 mm" for the achene.

## Habit and life form

- **Growth form wording** (user, 2026-10-30). A commonness word qualifies a
  form only when it governs the form noun ("tree or rarely a shrub"), not
  another adjective ("rarely dioecious shrub"). The same holds for any trait
  (user, 2026-11-02): a commonness word qualifies only the word it governs.
  "Inflorescences axillary or rarely terminal racemes" (Prance_1995 p. 169)
  scores the position (`usually` axillary, `rarely` terminal) and the kind
  (raceme, unqualified, so on the `usually` row) separately. Pandanus and other
  palm-like trees and shrubs score `palmoid` after the printed noun
  (`tree palmoid`), as AusTraits scores Arecaceae. Provisional
  (Kochummen_2000 question 4): "strangler" -> `plant_growth_substrate =
  hemiepiphyte` and "epiphyte" -> `epiphyte`, next to the growth form ("tree,
  up to 15 m tall, or strangler" scores tree and hemiepiphyte); "with free
  hanging aerial roots" -> `root_system_type = aerial_roots`, "without ..."
  -> `aerial_roots_absent`, "without or with" not scored.
- **Climbers** (provisional, Cheek_2012 question 2). "Climber to 15 m tall" goes
  to `plant_height_climbing_plant`, not `plant_height`. So does the stem length
  of a climber ("Herbaceous twiner. Stems 2--5 m long", *Ipomoea hederifolia*),
  with a note. For a plant that trails on the ground ("Stems prostrate, rooting
  at nodes, 20--40 cm", *Evolvulus nummularius*) it is `stem_length` (user,
  2026-12-31; Staples_2015 question 3). Stem diameter of climbing stems is not
  `stem_diameter`: keep it unmapped. Tendrils that support the stems are
  `plant_climbing_mechanism = tendrils`; "climbing by adventitious roots"
  (Freycinetia) is `adventitious_roots` (user, 2026-10-30). "Vine" ->
  `climber_herbaceous` unless stated woody; "liana" or "woody climber" ->
  `climber_woody`; drop the generic `climber` when a specific one is scored. A
  qualified climbing habit is a growth-form alternative: "shrub, rarely
  climbing" -> shrub `usually` + climber `rarely` ("climbing", "scandent" and
  "twining" count; "scrambling" alone does not).
- **Clumping is not clonality** (user, 2026-10-30). "Clustering",
  "clump-forming", "forming thickets" stay unmapped unless the text names a
  spreading organ (stolons, suckers, a spreading rhizome); then score
  `vegetative_reproduction_ability` and `clonal_spread_mechanism`.
- **Parasites and plants without chlorophyll** (user, 2026-10-30;
  confirmed by Balanophoraceae, Kiew_2010). Score `parasitic` (`holoparasitic`,
  `root_parasitic`, ...) only when the text states parasitism ("root
  parasite", "parasitic on roots"). "Lacking chlorophyll", "non-green",
  "achlorophyllous", "without ... chlorophyll" -> `plant_photosynthetic_organ =
  non-photosynthetic_plant`. The height of an emerging inflorescence or
  scape is `plant_height_reproductive`, not `plant_height`. Named hosts stay
  unmapped rows. Provisional (Kiew_2010 questions 1--3): "root parasites
  without ... chlorophyll" scores `root_parasitic`, not `holoparasitic`,
  since the word is not printed; scale leaves (bracts) on a leafless
  flowering shoot get no leaf trait; the dimensions of a "flowering
  tuber-branch" (the stalk from the subterranean tuber) and of the tuber
  itself stay unmapped, not `plant_height_reproductive` or
  `storage_organ`, until those questions are answered. Nectar or smell
  stated for an inflorescence goes to `flower_nectar_production` /
  `flower_scent_production` with the inflorescence in `entity_measured`
  (provisional, Kiew_2010 question 7).
- **Aquatic plants** (Kiew_2015, mappings pending its question 4). Whole-plant
  position in the water ("submerged aquatic herb", "floating") goes in
  `stem_growth_habit` (`submerged`, `floating`, `emergent`), and the habitat in
  `plant_growth_substrate` (`aquatic_rooted`, `aquatic_floating`,
  `semiaquatic` for marsh plants). Leaf position alone ("leaves floating",
  "submerged or just above the water surface") has no trait: keep it
  unmapped as `leaf | position in water (candidate trait)`. A rhizome in the
  habit statement is `stem_growth_habit` `rhizomatous`. Use
  `clonal_spread_mechanism` (`rhizome`, `stolon`, `stem_tuber`) only when the
  text says the structure spreads or propagates the plant ("propagate
  vegetatively by runners"). Do not score `storage_organ` from "fleshy
  rhizome". Do not copy `plant_growth_substrate` down when a member differs
  (aquatic genus with a marsh species); ask instead.
- **Ferns** (user, 2026-10-30, after the AusTraits fern rules; confirmed on 21
  Cyatheaceae species, Jaman_2020). Stipe -> `petiole_length`; frond or lamina
  -> leaf traits; pinnae, pinnules and segments -> leaflet traits. Name the
  division in `entity_measured` (`lamina`, `primary pinnae`, `pinnules`,
  `segments`, ...), as Wong_2010 names leaf kinds; do not add a `leaf_type`
  context. Pinna pairs stay as stated in `leaflet_count` with `unit = pairs`
  (`config/unit_conversions.csv` doubles them); counts of single pinnae use
  `{count}`. Tree ferns -> `plant_growth_form = fern palmoid`, other ferns (no
  trunk, Cibotium) -> `fern`; trunk height -> `plant_height` with
  `entity_measured = trunk`. "1-pinnate" ->
  `leaf_lamina_division = pinnately_compound`, "2-pinnate" -> `bipinnate`,
  "3-pinnate" -> `tripinnate`, "pinnatifid" / "bipinnatifid" as printed; expand
  "2--3-pinnate" to both. Sori, indusia, scales and spores have no trait: keep
  them unmapped. NorEzzawanis_2010 (Cibotiaceae) was rebuilt to these rules
  (Jaman_2020 question 10). Provisional (NorEzzawanis_2010 question 1):
  "tripinnatifid" has no level; score `bipinnate` (bipinnate with pinnatifid
  pinnules) and `leaf_compoundness = compound`. Provisional (Jaman_2020
  questions 1--5): trunk diameter -> `stem_diameter`, fronds in the crown ->
  `leaf_count`; hairs (not scales) on the costa, costules, costulets or veins ->
  `leaf_hairs_adult_leaves` with `entity_measured = pinna axes and veins`
  (rachis hairs, hairs on scales and glabrescent axes not scored); pinnule lobes
  cut almost to the costule are segments, shallower lobes stay unmapped; reduced
  basal, lowest, fertile and sterile pinnae or pinnules are leaflet rows kept
  apart by `entity_measured`; a single "largest" or "longest" size is a maximum.
  Two sizes for two leaf forms are both scored, each labelled with its form
  ("elliptic leaves", "broadly elliptic leaves", *Champereia manillana*;
  *Shorea ovalis*, Ashton_2004 p. 302; maintainer, 2027-01-01).
  NorEzzawanis_2010 also applies questions 2 and 3. Confirmed on two or three of
  the wave 6 families (Davalliaceae, Nooteboom_2013; Grammitidaceae,
  Parris_2010; Polypodiaceae, Hovenkamp_2013): fronds in two rows ->
  `leaf_arrangement = distichous`; "creeping, long" or "long-creeping" rhizomes
  -> `rhizome_form = long_creeping`; "strongly dimorphic" fronds ->
  `leaf_heterophylly = anisophyllous`, "monomorphic" -> `isophyllous`
  ("slightly", "weakly" or "not or slightly" dimorphic unmapped); a stipe
  "winged to base" or a lamina "decurrent to a long wing" ->
  `petiole_shape = decurrent`. Keep the two kinds of frond of one species apart
  in `entity_measured`: sterile and fertile, nest and foliage, simple and
  dissected (*Microsorum insigne*, Hovenkamp_2013 p. 147). Take
  `plant_growth_substrate`, and the height above ground of an epiphyte
  (`plant_height_epiphyte`), from the Ecology paragraph, one row per commonness
  word. "Quadripinnate" has no level: score the other printed levels (confirmed
  by Lindsay_2020). Provisional (Nooteboom_2013 questions 3 and 5;
  Hovenkamp_2013 question 9): "pectinate" has no level either. A "climbing"
  rhizome -> `stem_growth_habit = climbing`, and the growth form stays `fern`. A
  length smaller than the width of a narrow organ ("narrowly ovate 6--9 x 6--25
  mm") is a unit slip: score the width, keep the length unmapped and ask.
  Provisional (Adiantaceae, Lindsay_2020 questions 1--6): a bulbil at the frond
  tip -> `vegetative_reproduction_ability = vegetative` and
  `clonal_spread_mechanism = aboveground_clonal`, with the commonness word; a
  "dense tuft of fronds" -> `leaf_arrangement = fasciculate` ("closely spaced"
  or a spacing in mm unmapped); "flabellate" leaflets ->
  `leaf_shape = obtriangular`; "recurved" margins ->
  `leaf_margin_posture = revolute`, unless the text sets the two apart
  ("recurved ... but never revolute", p. 139); margins of a one-sided leaflet
  described side by side ("lower and inner margin entire, upper margin lobed")
  -> every printed level, on `entity_measured = leaflets`. A leaflet base given
  only as an angle ("90° or less") -> `acute`, more than 90° -> `obtuse`.
  Provisional (Aspleniaceae, Beentje_2020 questions 3--7): "3-pinnatisect" ->
  `bipinnate` and "4-pinnatisect" -> `tripinnate`; fronds "tufted in groups of
  8--20" -> `leaf_count`, as "7--12 per plant"; "proliferous" fronds (plantlets
  or buds near the apex) -> `vegetative_reproduction_ability = vegetative` and
  `clonal_spread_mechanism = viviparous` (a "bulbil" -> `aboveground_clonal`),
  "not proliferous" unmapped; a pinna base or margin described side by side
  ("basiscopic base cuneate, acroscopic base truncate") -> one row per side,
  with `entity_measured = pinnae basiscopic side` or `pinnae acroscopic side`;
  "marginal vein" -> `leaf_intramarginal_vein`. "Dimidiate" pinnae have no
  level.
- **Rheophytes** (stream-side plants). The word alone is no level: score the
  substrate the text prints ("lithophytic rheophyte on rock faces ... by
  streams" -> `lithophyte`, *Oreogrammitis universa*, Parris_2010). Add
  `semiaquatic` only when the text says that the plant is under water for a
  time ("often submerged", *Microsorum pteropus*, Hovenkamp_2013 question 8);
  the level means a plant that spends part of its life in water.
- **Lycophytes** (Selaginellaceae, Wong_2010; provisional, Wong_2010
  questions 2, 3 and 8). Score every leaf kind (lateral, median, axillary,
  main-stem and basal stem leaves) into the leaf traits and name it in
  `entity_measured`. Lateral and median leaves in four rows (heterophylly)
  are `leaf_heterophylly = anisophyllous`. "Suberect" ("arched ascending")
  is `stem_growth_habit = decumbent`. Rhizophores, strobilus symmetry,
  sporophylls, arista length and spores have no trait: keep them unmapped.
- **Small epiphytic ferns** (Grammitidaceae; provisional, Parris_2010
  questions 2, 5, 8, 9 and 11). Read how the introduction defines its density
  words: "occasional, < 1/mm2" hairs are a density, not a commonness word.
  "Deeply pinnately divided" or "lobed" -> `pinnatipartite`; with "to
  pinnate" or "or pinnate" both levels are one value and `leaf_compoundness`
  stays unscored. "Stipes in whorls" -> `leaf_phyllotaxis = whorled`, "in two
  rows" -> `leaf_arrangement = distichous`. "Stipes winged to base" ->
  `petiole_shape = decurrent`. "Epiphyte 1--2 m up" is
  `plant_height_epiphyte`, without a zero minimum. "110--510+ mm" keeps the
  maximum, with a note that it is a lower bound. Fertile pinnae given both
  unfolded and folded are scored unfolded.

## Sections other than the Description

- **Ecology, Distribution, Notes, Phenology** paragraphs require a reviewed
  pass. Use `raw/manual_rows.csv` when manual rows help; it has the same columns
  as `trait_data.csv`. Each row needs the source clause and page; set
  `population_region` when stated and `source_id` when citing another work.
  Values for plants outside the region follow the standing rule "Regions".
  Exclude values borrowed from another FPM or TFSS treatment. In Lim_2010, the
  Borneo measurements cited from Yii_1995 (TFSS) are not scored; the source text
  remains in the transcription. For TFSS observations stated only as Borneo,
  apply the unresolved-locality rule (standing rule "Regions"). Any paragraph
  (species, genus or family Reproductive biology, Ecology) that reports an
  observation on a named species, or cites another work for it, is scored on
  that species' own rows, not copied down, with the cited work as `source_id`
  and a blank `population_region` unless a place is stated (user, 2026-11-02,
  after Cheek_2012 question 9 and Prance_2012). A cited observation printed in
  both the FPM and the TFSS treatment is scored in both datasets, each with the
  cited `source_id`. When the cited work is the counterpart treatment itself,
  the passage is borrowed (standing rule "Regional counterparts") even if it
  names other species: DeKok_2023's Reproductive biology cites "Ng, 2002: 32"
  and restates Ng's D. ismailii and D. kaki as D. insidiosa and D. discolor; it
  stays unmapped (provisional, DeKok_2023 question 7).
- **Collection months** (provisional, DeKok_2023 question 2). Recent FPM
  species Ecology ends "Collected in flower from March to July and fruit
  from July to April" (also "in May", "between December and August"). Score
  the months as printed in `flowering_time` and `fruiting_time`, a range
  across the year end wrapping round, with a note that they are months of
  collections (Kiew_2015 did the same). Volume 5 prints lists with spans:
  "Flowering in March, June through December" (*Argyreia penangiana*,
  Staples_2015 p. 83), or "every month except February". `flora_calendar()`
  reads these; still read every season row. "Fruiting all year round" is every
  month (standing rule "Tropical, aseasonal").
- **Opening time of flowers** (user, 2026-12-31). `flower_opening_time` is the
  time at which the flowers open, as in AusTraits, not how long they stay
  open: "nocturnal, opening between 5--7 p.m." (*Dyera costulata*,
  Middleton_2011_2 p. 52) and "expand at sunset" (Bojo_1995) are `evening`.
  Score `night` when only "nocturnal" is stated.
- **Season or seed dispersers of a whole genus** (user, 2026-12-27). A
  flowering or fruiting season or a disperser stated without a qualifier for
  the genus ("Seeds are dispersed by frugivorous birds", Sterculia,
  Wilkie_2011) is scored at genus rank and copied to the described species
  that state none, with `flora_copy_genus_facts()`. Leave out species with
  "Fruits unknown" for dispersers. A statement on the whole family stays at
  family rank.
- **Fruits eaten by an animal** (user, 2027-01-02, as in AusTraits). "Fruits
  eaten by birds" gives `dispersers = birds` and `dispersal_syndrome =
  endozoochory`, also without the word "dispersed". People do not count
  ("eaten in curry dishes"). "Seeds eaten by" alone is seed predation, not
  dispersal: unmapped, with the detail "seed predation". Some datasets before
  2027-01-02 lack these values (#410).
- **Cues** (user, 2026-10-30). Fire is out of scope, other cues are not.
  Stated triggers of flowering or germination (rain, a dry spell, floods,
  temperature, gregarious or mast flowering) go to `flowering_cues` /
  `germination_cues` where a level fits, with the clause in
  `trait_value_raw`. Cues with no level stay unmapped.
  Nursery treatments (scarification, soaking) are not cues.
- **Pollinators** (Kiew_2015, pending its questions 17 and 18). Insects seen on
  flowers are `flower_visitor`. A pollinator stated without a hedge goes to
  `pollination_vector_known` or `pollination_syndrome`, as the text supports
  (user, 2026-10-30). A hedged pollinator ("suggesting bee pollination",
  "possibly beetle-pollinated") is scored with its hedge word in
  `scoring_certainty` ("Hedges" above). Self-pollination and cleistogamy go to
  `breeding_system` (`autogamy`, `cleistogamy`).
- **Cultivated plants of native taxa** (Kiew_2015, pending its question 19;
  whole cultivated and not-native taxa follow the standing rule). Score an
  observation on cultivated plants only when it is within the treatment's
  region, and say "cultivated" in `notes` and the
  trait's `methods` (Kiew_2015 Trigona bees on cultivated *Nymphaea
  nouchali*). Keep cultivation outside the region, in aquaria or at an
  unstated place unmapped (for example "In cultivation, it flowers in July"):
  an exception to the standing rule "Regions" until question 19 is answered.
  Do not score uses or the origin of cultivated populations.

## Taxa not scored

- **Excluded and incompletely known species** are not scored; list them in
  `taxon_flags.csv`. This holds for a fully described species printed without a
  name ("*Pouteria* sp. 1", Chai_2002 question 5): its label matches no name in
  the taxonomic reference, so its values could only sit at genus rank, and no
  other dataset can share it. Its description stays as unmapped rows, so it can
  be scored if the species is named. Cultivated and not-native taxa are scored
  (standing rule) and listed there too.
- **Named hybrids** (provisional, Cheek_2012 question 1). A "Named Hybrids"
  section after the species gets its own segmenter status (a `section`
  header with `status`, like "Excluded Species"). Hybrid descriptions that
  only compare the parents ("Intermediate between ..., like N. gracilis it
  has ...") stay unmapped sentence rows; hybrids are not copy-down members.
  List them in `taxon_flags.csv` as `named hybrid`.

## Before asking a mapping question

- **Australian precedent.** For a family that also grows in Australia, check
  how the AusTraits flora datasets score it (`ABRS_2023`, `NHNSW_2023`,
  `NTH_2023`, `RBGV_2023` in traitecoevo/austraits.build) before asking a
  mapping question.
