---
name: extract-traits-from-floras-my
description: Extract or resume trait data from Malaysian Flora family treatments (FPM, TFSS). Use when given family PDFs, asked to process or continue a family, or asked for extraction status. Covers resumable page-image review, transcription, segmentation, trait extraction, vouchers and QA. Single taxon-description papers are a rare side case.
---

# Extract traits from Malaysian floras

People start from [`README.md`](README.md): the commands in order and a
glossary of the terms used here.

One family treatment becomes one dataset `data/<Author_Year>/`. Treat FPM and
TFSS treatments as separate sources and datasets, even when they cover the same
family: different authors require distinct source citations. Use each
treatment's own author and year as its dataset ID; drop hyphens from the surname
(`CampbellGasis_1996`), because `build_setup_pipeline()` turns the ID into R
object names; if IDs collide, agree on distinct IDs before writing data. Process
one family at a time, also in a bundle of small families that share a PR; commit
each before starting the next. Process a large family in one run; stop partway
only when the prompt or the user asks for a pause (Soepadmo_2000 processed 100
species in one run).

- **Do not run `build.R`** unless the user or the prompt asks (for example
  an overlap check). Per-dataset checks (`dataset_test()`,
  `dataset_process()`; step 11) are enough.
- **Regenerate `build.R` for a new dataset** with
  `uvr run .github/scripts/setup_pipeline.R`, and commit `build.R` and
  `remake.yml`. CI fails a PR whose new `data/<id>/` leaves them out of date.

Worked examples, one per pattern. Every other finished family is in `data/`; its
`metadata.yml` questions and `notes` say what it decided. Add a row here only
for a pattern no row shows, and then drop one that it replaces.

| Dataset | Family | Source | Shows |
| --- | --- | --- | --- |
| `data/Yao_2010` | Pentaphylacaceae, FPM vol. 1 | scanned PDF, 1 taxon | `flora_hand()`, monogeneric copy-down, hedges |
| `data/Prance_2012` | Chrysobalanaceae, FPM vol. 3 | born-digital PDF, scripted clause parser, 14 species and 5 subspecies | species and subspecies descriptions both scored; differential-only subspecies inherit; `(elsewhere ...)` asides dropped; receptacle tube; cited Ecology observations |
| `data/Beentje_2023` | Pandanaceae, FPM vol. 10 | born-digital PDF, scripted clause parser, 50 species | first monocot; syncarp is not the fruit; palmoid growth forms; cultivated and not-native taxa scored with notes; hand rows for clauses whose subject is two chunks back |
| `data/Jaman_2020` | Cyatheaceae, FPM ferns vol. 3 | born-digital PDF, 21 species, hand-scored pieces | tree ferns; fern rules confirmed; pinnae, pinnules and lobes as leaflets by `entity_measured`; multi-level family value copied by hand |
| `data/Kochummen_2000` | Moraceae, TFSS vol. 3 | 2007 electronic text, scripted clause parser after Soepadmo_2000, 171 species and 5 single-infra taxa | figs and syncarps are not fruits (colour only); 72 Ficus species described only in the key, fed to the parser; stranglers as hemiepiphytes; genus Ecology pollinator copied down |
| `data/Hou_2000` | Leguminosae-Caesalpinioideae, TFSS vol. 3 | 2007 electronic text, scripted clause parser after Ashton_2004, 42 species and 6 infraspecific taxa | compound leaves (leaf vs leaflet sentence, leaflet pairs, bipinnate pinnae); pods; subfamily as the family rank; key-only genera |
| `data/Ashton_2004` | Dipterocarpaceae, TFSS vol. 5 | 2008 electronic text (";" as U+037E), scripted clause parser after Soepadmo_2000, 267 species and 40 subspecies | largest family so far, one run; nut is the fruit, calyx wings unmapped; subspecies described only in a key not scored; descriptions split by figure pages; family Ecology by hand |
| `data/Nooteboom_2010` | Symplocaceae, FPM vol. 1 | scanned PDF, OCR draft cleaned by script and every page image-checked, scripted clause parser after Prance_2012, 22 species and 18 infraspecific taxa | single-variety species carry the description at variety rank; varieties with no description inherit; calyx lobes as sepals; comma lists of alternatives not scored; a Singapore-only species flagged |
| `data/DeKok_2023` | Ebenaceae, FPM vol. 10 | born-digital PDF, scripted clause parser after Ng_2002, 63 species and 9 varieties | FPM counterpart of Ng_2002; "Leaves:" and "Male flowers:" pieces; chunk parts (tube, lobes, apex, base); corolla tube and lobes measured apart; collection months from Ecology; one local variety described under the species |
| `data/Phoon_2012` | Olacaceae, FPM vol. 3 | born-digital PDF, `flora_hand()`, 10 species and 3 varieties | FPM counterpart of Tipot_1995; varieties in a key and with descriptions; monotypic genera with no description; flowers described from a Laos specimen scored with no region; cited dispersers get `source_id` |
| `data/Tawan_2004` | Thymelaeaceae, TFSS vol. 5 | 2008 electronic text (";" as U+037E), scripted clause parser after Kochummen_1995_2, 36 species | one perianth whorl (calyx lobes as sepals and merism, its tube as flower shape); petaloid appendages and parastyles have no trait; immature fruits and incompletely known species ("sp. 1") not scored; sizes that contradict the description kept unmapped; 3 species described in full only in a key, fed to the parser |
| `data/Bramley_2011` | Lamiaceae s.l., TFSS vol. 7 | born-digital PDF (en dash printed as U+0001 in places), scripted clause parser after Middleton_2004, 51 species and 2 key-only species | simple and compound (also unifoliolate) leaves in one family; two-lipped corollas measured lobe by lobe (`entity_measured`); one-seeded pyrenes counted as seeds; locules are half carpels |

## Shared scripts

Shared code lives in `scripts/` (sourced from the repository root, never
copied into the dataset folder). Do not copy a whole parser from a previous
family: `Lim_2010/raw/build_trait_data.R` is a 2,000-line copy of the
Coode_2018 one.

| Script | Does |
| --- | --- |
| `scripts/flora_fetch.R` | `flora_fetch(family, flora)`: local path of one MyFlora PDF; downloads it once from FRIM if missing, no retry, at most one attempt per 10 min; `flora_md5_check(path)` warns when the PDF differs from its pinned `md5` |
| `scripts/flora_source.R` | PDF text-layer check, born-digital page flags, render pages, read transcription, number comparison transcription vs layer; `flora_read_pdf_lines()` caches the layer in `inst/extdata/myflora/text/` by PDF checksum (`flora_pdf_text()`) |
| `assets/myflora_metadata.csv` | one row per MyFlora PDF: family, flora, volume, year, `text_layer` (`born_digital` or `scanned_ocr`), the page counts behind it and the `md5` of the PDF the datasets were built from; the script that built it is not in the repository, so add a missing PDF's row by hand from `flora_pdf_check()` |
| `assets/flora_references.csv` | one row per entry of the reference lists printed in the local PDFs (only volume chapters have one; family treatments cite inline): `key` (`Surname_Year`), full `citation`, chapter, flora, volume, `pdf_page`; rebuild with `flora_build_references()` in `scripts/flora_references.R` |
| `scripts/flora_review.R` | persistent page manifest, bounded review queue, on-demand rendering and next-chat handoff |
| `scripts/flora_segment.R` | headings, blocks, paragraphs, sections, page lookups, text of species described only in a key (`flora_key_paras()`); heading patterns are a parameter (`assets/heading_config_examples.R`) |
| `scripts/flora_parse.R` | normalisation, sentence and piece splitting outside parentheses, range and `a x b` parsers, commonness rows, dictionary scoring |
| `scripts/flora_describe.R` | the shared description parser (pilot, #414): `flora_describe_paras()` splits each description into organs and scores every piece (step 4); the organs are in `assets/flora_organs.csv`, and the traits of each organ in `assets/flora_routes.csv`; `flora_write_dataset()` is the last step: copied values, flags and the output files |
| `scripts/flora_assemble.R` | scorer row collector, copy-down, species to infraspecific inheritance, duplicate merge, final column order, `data.csv`, unmapped summary |
| `scripts/flora_hand.R` | row helpers for tiny families and single papers (`row`, `un`, `tri`, `rng`, `ext`) |
| `scripts/flora_clauses.R` | clause-by-clause scripts for small families: `taxon`, `P`, `S`, `C` and one-letter scorers (Phoon_2012) |
| `scripts/flora_qa.R` | `flora_qa(id)` tables; `flora_dataset_test(id)` |
| `scripts/flora_rerun.R` | `flora_unmapped_find(pattern)` across datasets; `flora_rebuild(ids, workers)` reruns builds in parallel |
| `assets/flora_dictionary.csv` | shared term regex to level rows, loaded by every dictionary-based family parser; `source` names the datasets that added each row; grow it, do not fork it |

The scripts are tested by `scripts/test-flora-*.R` and by rebuilding every
dataset built with them ("Changing this skill"). They are read-only with
respect to `data/`, apart from `flora_make_data()`, which writes
`data/<id>/data.csv`.

## Agent notes

For agents only; people can skip this section.

**Running R.** `Rscript` is not on the shell `PATH`. From the repository root,
run a script with `uvr run <file.R>`; for a one-liner use
`~/.uvr/r-versions/4.6.0/bin/Rscript.exe -e '...'` (the project `.Rprofile`
selects the `.uvr/library`). Check `.r-version` if the version path fails. On
Windows, write a scratch `.R` (or `.py`) file with the file-writing tool and run
it (`uvr run <file.R>`) instead of using `-e` or a heredoc: `Rscript.exe -e`
breaks on `&` inside strings, and Git Bash heredocs collapse `\\` to `\` in R
and Python code alike, so regexes and Windows paths break silently
(Kochummen_2000). Where a heredoc cannot be avoided, use `[.]` instead of `\\.`.
On Linux (cloud sessions) R needs a UTF-8 locale. The project `.Rprofile` sets
`LC_CTYPE` to `C.UTF-8` when the session is not UTF-8; if it warns that it could
not, set `LANG=C.UTF-8` first. Under the C locale
`yaml::read_yaml("config/traits.yml")` stops at the first non-ASCII character
and silently returns about 190 of the 684 traits.

- **Branch.** A prompt that names a branch after the dataset ID applies to
  local work. Cloud agent sessions (Claude Code on the web, Copilot) are pinned
  to a harness-assigned branch such as `claude/happy-bardeen-tk22fm`: use it,
  note it in the PR, and do not treat it as an "existing branch" stop.
- **Editorial guides.** Do not report the missing guides as a blocker.
- **Scanned-source review across chats** (step 2). The user can say "continue
  <id>" in a new chat; read only its `raw/review_handoff.md`, manifest, and next
  batch, not old chat history. A reclaimed cloud container loses the image
  directory and the uncommitted queue files, so "continue <id>" cannot resume
  there. Finish a cloud review in one session (Kiew_2010).
- **Vouchers** (step 8) can be done by a cheaper model.
- **The editor reformats R files on save** (air). Exact-match edits fail after
  a save: re-read the lines and edit by line number, or rewrite the file.

## Standing rules (user decisions)

- **Editorial guides control source interpretation.** For FPM and TFSS, apply
  the relevant formal guide before any rule below or any pattern inferred from
  a published family treatment. The extraction workflow is secondary evidence:
  revise its assumptions when the guide specifies a different treatment
  structure, scope, description ownership or rank. FPM guidance is *Guide to
  Preparing Manuscripts for The Flora of Peninsular Malaysia* (Kiew et al.,
  2006); TFSS guidance is *Guide to Preparing and Editing Manuscripts*
  (Soepadmo & Wong, 1995). Do not use one guide to interpret the other flora.
  "Formal flora treatment grammar" below is their digest and is the operative
  version. The guides themselves are in `inst/extdata/myflora/pdf/` on the
  user's computer (git-ignored): `guideline_FPM_Manuscripts.pdf` (scanned: read
  the page images) and `pd186-91-3 rev1(F) e_Guide to Preparing_E.pdf` (TFSS).
  If a guide disagrees with the digest, follow the guide and tell the user so
  the digest can be corrected. Authors do not always follow their guide: where
  the printed text departs from it, read what is printed.
- **In doubt, look at AusTraits first** (user, 2027-01-02). Do this at each
  decision point: before you write a scoring rule, or a script for a case that
  this skill does not cover, and before you ask the user. Look up how AusTraits
  handles the same case, in its sister skill
  (`.claude/skills/extract-traits-from-floras`, branch `develop`) or its shared
  parser (`data/ABRS_AtoM_2026/raw/build_data_csv.R`, branch
  `flora-extractions-2026`), both in `traitecoevo/austraits.build`. Its team
  supports MYtraits: reuse what fits, and credit it in the code. Do not follow
  it blindly. Its floras and some of its conventions differ (`README.md`,
  "AusTraits and MYtraits conventions"), and a standing rule here comes first.
  In the PR or the question, say in one line what AusTraits does, whether you
  followed it and why; "AusTraits has no such case" is an answer too.
- **Names as printed.** Do not match to a taxonomic backbone during extraction;
  alignment is a separate step (step 11). Keep `sp. nov.` under its printed
  label and flag it.
- **Do not invent traits.** Only traits in `config/traits.yml` (MYtraits' own
  copy; re-read it each time) get a `trait`. Everything else is an unmapped
  row (below).
- **Score only what the text states.** No pollinator, dispersal or
  `inferred` typical values from morphology. Negative phrases ("without
  stipules") are not scored when the trait has no `absent` level; list them as
  unmapped. `flora_cat_rows()` enforces this: a term after "without", "not",
  "no", "non", "never", "lacking", "neither" or "nor" in its chunk is not
  scored, up to a "but" ("not cuneate but rounded" scores rounded). Levels
  matching `flora_absence_level_re` (`absent`, `glabrous`) stay scorable.
  "With or without X" (`flora_varies_re`) is not a negation: X is scored and
  the row noted, since the phrase says X varies (user, 2026-12-05; #243). "X
  or not" is read the same way. "Hardly", "scarcely" and "barely" deny only
  the next word: "hardly buttressed tree" is a tree (#378). Do not write a
  local guard for this; pass `negation_re = NULL` only where the
  dictionary scores the negation itself. Watch negation and contrast in any
  clause ("not", "never",
  "rather than", "unlike"): "insect-pollinated rather than self-pollinating"
  scores insect, not self.
- **Regions.** The FPM guide makes a species description Peninsular Malaysian;
  the TFSS guide makes it Sabah--Sarawak, or Bornean when stated as such. Retain
  a source's stated regional scope in `population_region` and `notes`. Accept a
  TFSS `Borneo` record when it cannot be resolved to Sabah or Sarawak, but flag
  its unresolved locality. Do not treat an unspecified Borneo locality as
  Malaysian. A value that the flora gives for a treated species from plants
  outside the region, or that may come from there, is scored with a blank
  `population_region` and a note (user, 2026-12-31; before, only for cultivated
  and not-native taxa): "style (China) 4--5 mm long" (*Siraitia siamensis*,
  DeWilde_2012 p. 121). Still not scored: "(elsewhere ...)" in a genus
  description, which describes other species, and taxa from elsewhere that the
  flora names but does not treat. One case stays unscored by decision: the male
  raceme marked "(Sumatra)" (DeWilde_2012 question 2).
- **Cultivated and not-native taxa are scored** (user, 2026-11-02: useful for
  applied ecology and horticulture). Taxa in a treatment's "Cultivated Plants",
  "Not accepted as native" or similar section are scored like native species and
  are copy-down members. Each mapped row gets a note naming the section. A
  not-native taxon has no local record, so its rows get a blank
  `population_region`, also for values stated for plants elsewhere ("elsewhere
  in wild state 150--220 x 7--9 cm", male flowers "not seen in Peninsular
  Malaysia"), which get a note. The same holds for a taxon treated among the
  native ones but only cultivated in the region (*Allamanda cathartica*) or not
  yet recorded there (*Carissa spinarum*): blank `population_region`, a note,
  and a question for botanists in `metadata.yml` (user, 2026-12-31,
  Middleton_2011_2 question 2; expect more taxa like this). Sizes of harvested
  or pruned plants are scored with a note saying so (Beentje_2023 question 8).
- **Habit is scored for every taxon the treatment names, described or not**
  (user, 2026-11-04: growth form is in `traits.yml` and must not be lost).
  A taxon with no description of its own still gets the habit the
  treatment states for it: a species or whole genus annotated only in a key
  ("Woody climbers", "Dioecious root-climber"), a taxon named in a family or
  genus remark ("one species, a pantropical shrub (D. viscosa)") or a
  cultivated taxon named in a key. Score `plant_growth_form`, and
  `plant_growth_substrate` and `plant_climbing_mechanism` when stated, with
  the step 4 habit rules (qualified alternatives, stranglers as
  hemiepiphytes, root-climbers as `adventitious_roots`). "Creeper" is `climber`,
  with a note quoting the word and no climbing mechanism unless stated (user,
  2026-12-28; Kochummen_2000 question 2). Exception: a creeper is `herb`, with
  a note giving the reason, when the text says that its stems run along the
  ground (prostrate, or rooting at the nodes) and gives climbing as absent or
  occasional (user, 2026-12-31; *Ipomoea pes-caprae* "prostrate, sometimes
  twining, rooting at nodes", Staples_2015 question 8). Keep the climbing rows
  that the text states, and score the stem length as `stem_length`. "Creeper or
  climber" and "twiner or creeper" stay `climber` unless the stems are said to
  be prostrate (*I. littoralis* "prostrate, rooting at nodes, or tips
  twining"), and so does "creeper" with no other evidence. Put the rows in
  `raw/manual_rows.csv` at the taxon's printed rank, with
  `rank_scored_from` blank (`flora_make_data()` labels it by
  `taxon_rank`), `source_section` naming the key or remark, its page, and a
  note. A genus annotation is not copied down to species the flora
  does not treat. Keep the whole annotation as one unmapped row on the
  same taxon. Excluded, misapplied and out-of-region taxa are not scored.
  In `taxon_flags.csv`, keep the `key annotation` status and count the new
  rows.
- **Native species described only in a key: scored in full** (user,
  2026-12-27; short notes too, 2026-12-28). Score everything the text states,
  whether a full description or a short note ("Leaves leathery"). Keep the text
  in `raw/manual_rows.csv` and pass it to the parser with `flora_key_paras()`,
  cut before the distribution (`until`; Kochummen_2000, Tawan_2004,
  Middleton_2004; short notes, Bramley_2011). Add what the parser misses by
  hand. Family and genus values are copied to it. This does not cover
  cultivated species or infraspecific taxa ("Infraspecific taxa").
- **The key line that leads to such a species** (user, 2027-01-02, #408).
  The line directly before the name of a native species described only in a
  key ("Petiole hairy ... F. kerkhovenii") is about that species alone. Compare
  it by hand with the description after the name:
  - a trait the description does not state: score it (habit too);
  - the same statement again: no row;
  - a different statement (description "10--20 x 5--8 cm", key "12--19 x
    6--10 cm"): score only the description, and keep the key text as an
    unmapped row whose detail says what the description has;
  - new text with no trait: an unmapped row, as in a description.
- **How to record that key line.** Limits are read as in descriptions: "to 4 cm
  long" gives a maximum. A limit that only separates two species ("at most 3 cm
  wide", "less than 5 m", "more than 10 cm") is not a measured value: unmapped
  (user, 2027-01-02, as in AusTraits). Use the section
  `Key to <Genus> species (lead)` and the page of the line, which can be the
  page before the name. Type the rows in the build script (Wong_1996) or in
  `raw/manual_rows.csv`, taken out with `flora_key_leads()` before
  `flora_key_paras()` and bound to `own` before `flora_copy_down()` (`leads` in
  Bramley_2011). Do not run key lines through a description parser: it stops on
  organs it does not expect. Species with their own treatment: the next section,
  "Shared rules".
- **A key line shared by several species** (user, 2027-01-02, as AusTraits does
  for papers). "Flowers solitary" (Wong_1996 p. 195) leads to four *Fagraea*.
  Each line on the path to a native species described only in a key is scored
  for that species with `rank_scored_from = species_group`, when neither its
  description nor its own line states the trait. Never copy a number or a hedged
  statement. Where two lines of the path differ, the one nearer to the species
  counts. A line shared by several genera is not scored. Before the first use,
  settle in #410 how the scripts keep the rank: `flora_key_leads()` rows are
  bound to `own`, whose `rank_scored_from` is cleared at the end. Datasets
  before 2027-01-02 still lack these values.
- **Regional counterparts.** Do not score a value borrowed from another FPM or
  TFSS treatment, even when quoted in the current treatment. That flora will be
  ingested as its own source; retaining the borrowed value would duplicate it.
- **Informal forms** are merged into the species with a `form` context.
- **"sometimes" and "often"** are accepted in species treatments, never copied
  down from genus or family.
- **Tropical, aseasonal.** Never convert seasons to months; months only when
  the text gives them ("flowers throughout the year" -> `yyyyyyyyyyyy`, noted).
  "Throughout the year, mainly in March--May" -> the March--May calendar on a
  `mainly` row plus `yyyyyyyyyyyy` on an `occasionally` row (user, 2026-10-30).
- **No fire block** and no southern-hemisphere, orchid or geophyte conventions.
  Non-fire cues are kept (step 4, "Cues").
- **Source units** stay in `unit`; metadata `unit_in: unit` converts. Ranges in
  text columns are written `a--b`.
- **Mapped and unmapped records live together** in `raw/trait_data.csv`.
- **Metadata is edited by hand** (see step 10); no generator scripts kept.

## Formal flora treatment grammar (primary source context)

Use this section to segment and interpret a treatment. It has priority over
regularities observed in published FPM or TFSS family PDFs, including examples
already in this repository. It describes authoring conventions, not a reason to
invent an unprinted character.

### Shared rules

- A treatment is hierarchically ordered: family; genus; species; and, where
  present, infraspecific taxon. The family and genus descriptions state their
  own ranks. A species description supplies states not universal at genus rank;
  it is not a restatement of universal family or genus states. Treat this as
  evidence for rank ownership and copy-down review, not automatic proof that a
  silent species has every higher-rank character.
- Ignore keys as trait evidence. Their couplets are identification devices,
  not descriptions. Use them to detect taxon order and boundaries only. Do not
  parse a key lead or its dotted indicator line into `trait_data.csv`. This
  holds for every species with its own treatment, also where the key states a
  trait the description lacks (user, 2027-01-02; AusTraits does the same for
  floras). The exceptions are the habit of a taxon omitted from detailed
  treatment (standing rule "Habit is scored for every taxon") and native
  species described only in a key, with the line that leads to them (the two
  standing rules after it).
- Identify labelled blocks before parsing: `Distribution.`, `Ecology.`,
  `Uses.`, and `Taxonomy.` begin on the heading line. Species treatments also
  contain nomenclatural matter (`Basionym:`, `Type:`, `Synonym:` or
  `Synonyms:`), vernacular names and sometimes conservation status, maps,
  figures or notes. These are not Description text. Review the applicable
  Ecology, Distribution, Uses, and conservation blocks manually for eligible
  MYtraits observations, retaining provenance and applying standing rules.
- Description order is an extraction aid. A shift in this order normally marks
  a new organ, not a continuation of the previous character. Keep wording
  verbatim if clause ownership remains uncertain and flag the decision.
- Check who owns a clause (wave 5 round 2): a stalk's size is not the
  organ's ("ovary ellipsoid ... with a distinct stalk c. 2 mm long"); after a
  fruit or seed tip, hairs, gloss and colour go back to the whole organ
  ("apex acute, glabrous, rather glossy, green"); a commonness word belongs
  to the word it stands by ("trees, often buttressed"); "buttresses absent"
  is not buttressed.
- The guides require metric SI abbreviations (`m`, `cm`, `mm`) and British
  English spelling. Preserve printed units and wording in raw fields; do not
  "correct" a source to fit an inferred convention.

### Family and genus descriptions

- A family with one genus worldwide has no family description; its `Only one
  genus.` statement is not a trait. A genus description remains required when
  that genus is monotypic. Do not infer a missing family description from the
  genus treatment.
- Read family and genus descriptions in this sequence: habit; stipules;
  leaves (arrangement and type); reproductive structures. For flowering plants,
  continue with inflorescence, flower sexuality, symmetry, merism, fusion,
  stamens, anthers, filaments, ovary, ovules, placentation, style and stigma;
  then fruit and seed. FPM additionally directs gymnosperm, fern and fern-ally
  reproductive structures, and relevant herbaceous stem or root structures.
- A family description can include distribution, ecology, uses and taxonomy;
  a genus treatment additionally has its own number of species and key. These
  sections define scope and taxonomic context. Do not elevate their general
  prose to a species observation without an explicit, eligible statement.

### Species descriptions and local scope

- Read the species Description in this order: habit; woody bole and
  buttresses where applicable; bark, inner bark, sap and sapwood; twigs or
  branches; stipules; leaves; inflorescence; flowers; fruit; seed. For ferns,
  include rhizome and relevant reproductive structures and spores. For
  gymnosperms, include cones and seeds. For herbaceous taxa, include relevant
  stem and root structures. These sequences override an organ order inferred
  from a particular published treatment.
- Within leaves, expect arrangement, type, petiole or petiolule, rachis and
  leaflet counts where compound, then blade or leaflet texture, shape, size,
  base, margin, apex, venation and indumentum. Within flowers, expect
  sexuality, symmetry, merism, calyx, corolla, stamens, disc, ovary, carpels,
  style, stigma and ovules. This prevents dimensions or indumentum from leaking
  across adjacent organs. The blade itself runs shape, size, texture,
  indumentum, base, margin, apex, venation in the FPM guide, and texture, shape,
  size, base, margin, apex, veins, indumentum in the TFSS guide.
- FPM asks each species to state a character that varies in its genus,
  "including the negative character state". An absence in a species description
  ("stipules absent") is therefore a statement, not filler.
- FPM descriptions describe the species as known in Peninsular Malaysia. TFSS
  descriptions describe it as known in Sabah and Sarawak, or Borneo generally.
  A guide explicitly requires a wider-than-local range to be labelled (for
  example, `outside Borneo`). Do not score it as a local value: standing rule
  "Regions".
- FPM prints diagnostic characters in italics, so italic and roman text mix
  inside one clause (e.g. "*Trees* (elsewhere shrubs ...)"). Italics mark
  diagnostic value, not scope, rank or region; they do not change scoring.
  Transcriptions need not keep them.
- FPM can include `Conservation status.`. It is a distinct source section, not
  an ecological or morphological description. Keep it unmapped unless a
  configured trait explicitly supports it.

### Infraspecific taxa

- For **two or more** infraspecific taxa, both guides place a full species
  description, including regional variation, before a key. Treat that
  description as species-rank text. In TFSS, the following infraspecific
  annotations provide nomenclature, type details, synonyms, vernacular names,
  distribution and notes; do not assume they contain a separate description.
  In FPM, each infraspecific treatment may include its own description and
  later sections; segment and score those statements at infraspecific rank.
- For **one** infraspecific taxon in the flora region, both guides make its
  description the description of the taxon representing the species locally.
  Segment it at infraspecific rank and retain the species parent. Do not create
  a separate species-level morphological row merely because the heading starts
  with a species name.
- **Described only inside a key: not scored** (user, 2026-12-07). A
  subspecies, variety or form printed only in a "Key to varieties" (or
  subspecies, or forms) under its species gets no trait rows: not from the
  couplet, not from text after its name, and no values inherited from the
  species. Keep each annotation as one unmapped `Infraspecific annotation` row
  at its rank and list the taxon in `taxon_flags.csv` (as in Kochummen_2000).
  A taxon with its own treatment after the key is scored as above. A taxon that
  is the only one of its species in the region, and whose text in the key to
  *species* is the only text on that species, is scored like a species described
  only in a key, at its own rank (*Erythroxylum iwahigense* forma *calcicola*,
  Chung_1996; user, 2027-01-01). A
  climbing variety annotated in a key to *species* still gets its habit
  (standing rule). In TFSS, call `flora_unscore_key_taxa()` just before
  `flora_merge_duplicate_keys()`: it empties the infraspecific taxa of each
  species that has its own description (Ashton_2004). Do not use it for FPM,
  where a variety can have its own treatment after the key.
- A **forma** ("forma sarawakensis W.J. de Wilde") is a formal infraspecific
  rank (`taxon_rank = forma`, name as printed "Knema percoriacea forma
  sarawakensis"; alignment writes "f."). Treat it like a variety. It is not an
  informal form merged into the species with a `form` context (provisional,
  DeWilde_2000 question 2).

### Vouchers and figures

- Type details follow `Type:` and can include collector, number or `s.n.`,
  date, locality, country, state or province, and repository. Extract them by
  hand under step 8. Retain an uncertain or absent holotype/lectotype
  designation exactly as printed; do not infer status from repository order.
- Both guides require published figures to be identified when they are types.
  A figure caption can also identify the specimen on which an illustration was
  based. Parse it only as a voucher when separately transcribed and verified;
  never use caption morphology as a species description.

## Workflow

Each step is marked **G** (general: use the scripts) or **B** (bespoke: per
family, guided by the checklist).

### 1. Choose the source and check the text layer (G)

- Get the PDF with `flora_fetch(family, flora)` (`scripts/flora_fetch.R`,
  `flora` is `"FPM"` or `"TFSS"`). It returns the local path and downloads
  only when the file is missing. Fetch one family per conversation. If
  `flora_fetch()` fails, stop and report to the user; do not retry, call it
  again, or try another family. The FRIM server has broken down before.
- The `md5` column of `assets/myflora_metadata.csv` pins the PDF each dataset
  was built from (`tools::md5sum()`). `flora_fetch()` and
  `flora_read_pdf_lines()` warn when the local file's MD5 differs, and
  `flora_rebuild()` reports it as `ok; <warning>`; a blank `md5` is reported
  as a message. On a mismatch, stop and tell the user: FRIM may have replaced
  the PDF. The copy a dataset was built from stays canonical. When you
  start a dataset from a PDF with a blank `md5`, fill it in the same PR.
  Never commit the PDF itself.
- Sources are `inst/extdata/myflora/pdf/FPM/<Family>.pdf` and
  `inst/extdata/myflora/pdf/TFSS/<Family>.pdf`. If both treat a family, extract
  each as a separate dataset under its own author/year citation; never merge
  their descriptions or attribute one author's values to the other.
- Look up the PDF's `text_layer` in `assets/myflora_metadata.csv`. As of
  2026-10, 28 FPM PDFs are `scanned_ocr` (the 2010 vol. 1 style: page scans
  with an Acrobat OCR layer, some pages converted to plain text); the other 97
  FPM and all 81 TFSS PDFs are `born_digital`. A producer name does not decide
  this: Acrobat Pro DC wrote both kinds. `flora_pdf_check()` returns the same
  `text_layer` plus glyph and OCR-slip counts; for a PDF missing from the
  table, inspect a few page images and add its row by hand.
- Use `pdftools::pdf_text()` rather than terminal `pdftotext` output to inspect
  special characters.

### 2. Decide the text source (B, user rule)

Do not block extraction while seeking a better copy. A born-digital text layer
is the publication's own text, so checking it against page images cannot find
misreads; image checking is for scans.

- **`born_digital`: read the layer with `flora_read_pdf_lines()`; no routine
  image check.** Run `flora_layer_flags(pdf, pages)` on the treatment's PDF
  pages and look at a page image only for what it or later steps flag. It
  returns flagged pages only; an empty result means no page needs an image
  check for these reasons:
  - `odd_page_number`: printed page missing or off the usual offset. Fix the
    treatment boundaries or page mapping from the image.
  - `low_text`: a plate, map, or text set as a picture. Plates need nothing
    unless a caption supplies a voucher; transcribe any treatment text that is
    a picture. The caption can be part of the picture (Madani_1995 pp. 327,
    331, 337), so look at the image of every flagged plate.
  - `bad_glyphs`: characters the layer could not map (often an en dash or
    multiplication sign from an unembedded font), plus the Symbol-font dot
    operator `⋅` (U+22C5) used for the multiplication sign in Adema_1996,
    and the Greek question mark U+037E printed for ";" (TFSS segmentation,
    below; `flora_read_pdf_lines()` converts it, so it needs no repair), and
    C0 control characters: TFSS vol. 7 (Sterculiaceae, Myrtaceae,
    Lamiaceae) prints every "×" as U+0001, which reads as a blank between
    the numbers of a size; `flora_read_pdf_lines()` reads it as "×" there,
    so it needs no repair (Wilkie_2011). Elsewhere U+0001 stays: Lamiaceae
    prints the superscript 1 of its author lines with it, and the front
    matter an em dash (image-checked). Italic sizes print "×" as U+0003
    ("1.5–9 U+0003 0.5–5 cm"), which the keys also use for "½" ("2½x as
    long"); it is read as "×" only when spaced between numbers (Ashton_2011,
    Myrtaceae pdf 18 and 55).
    Read the image and repair the others in `raw/source_fixes.csv`. Other
    substitutes may exist: if a page image shows a sign that the layer gives as
    an unexpected character, add it to `.flora_bad_glyph_re` in
    `flora_source.R`.
  - Reading-order problems (two columns, tables, side captions) show up as
    segmenter anomalies or QA failures; check those pages' images.
  - Decimals set with a space after the point (`1. 5 cm`, `0.1–0. 2 mm`)
    split a number in two, and nothing flags them. Grep the description
    text for `\d\. \d` and repair with one blank-page regex row in
    `source_fixes.csv` (`(?<=\d)\. (?=\d)` -> `.`), applied to Description
    paragraphs only so sentence ends in other sections are untouched
    (Cheek_2012, eight numbers on pp. 257--271).

  Typos in the published text are not OCR errors. Repair one only when the
  intended value is certain, give the reason as a source typo, and raise a
  question when the repair changes a value (Hughes_2013 `c. 2 m long`).

- **`scanned_ocr`: full image check.** Use the available OCR layer to draft and
  locate text, but verify each scored clause, number, taxon heading and page
  assignment against the rendered page before accepting it. Rendering alone is
  not review. If verification is incomplete, label the extraction provisional;
  do not call unverified rows complete or release-ready. Render the treatment
  pages (`flora_render_pages()`, 220 dpi) and read the full-page image
  (`p<NN>_full.png`) by default; it was legible on all 39 text pages of
  Nooteboom_2010. Read the top and bottom halves it also writes only where
  the type is too small to read on the full page. Check the OCR
  draft against the page images, save corrected, image-checked text in
  `raw/<Family>_transcription.txt`, and feed `flora_read_transcription()` to
  `flora_segment()`. Do not discard useful OCR text just because it needs
  checking. Include text pages and relevant plate captions.
  `flora_read_pdf_lines()` reads the PDF layer again, not the corrected
  transcription; do not accidentally segment the unchecked layer.
  - For a large treatment, work page by page and record which pages or clauses
    remain unchecked. Keep its status provisional until source reconciliation.
  - Use `flora_compare_numbers()` as a review aid, not a pass/fail test. Check
    differences and measurements it misses against page images. It ignores
    dash, x-sign and line-break differences, so what remains are real OCR
    slips such as split decimals ("1. 75", Kiew_2010).
  - In the FPM 2010 vol. 1 scans the OCR layer is close to the print, so a
    draft cleaned by script and then read against the full-page image
    (legible at 220 dpi) is enough. Script the systematic slips first: every
    en dash between numbers is a hyphen, "x" stands for "×", and the bare
    page numbers and running heads are in the layer. Then look for the
    slips a script cannot settle: a degree sign read as a final zero
    ("90-1000," for "90–100°", "25°-1800 angle", "40-900 angle"), "I" for
    "1" ("I-celled", "lateral veins I 0-17"), split decimals ("7 .5"),
    dots joining words ("with.fine"), key labels ("Sa." for "8a.",
    "lla." for "11a.") and garbled map frames and compass letters
    (Nooteboom_2010, 22 OCR pages). Parenthetical extremes ("(0.5}-1",
    "(--6)") and collector numbers ("SFNJ 1332" for SFN 11332) are the
    usual victims elsewhere in the text (Yao_2010). Check units and month
    names too: "mm" read as "m" gives a plausible size for some organs,
    and "Julv" or "Mav" drops a month (AusTraits sister skill, book scans).

- Keep errors visible in the draft. Record repairs in `raw/source_fixes.csv`
  (`pattern, replacement, page, reason`) and apply them with
  `flora_apply_fixes()` using printed pages. The transcription fed to the
  segmenter must already have correct headings and page markers: this helper
  does not repair them or edit the file.

#### Resumable scanned-source review

Source `.github/skills/extract-traits-from-floras-my/scripts/flora_review.R`
from the repository root. This is the small prepare/next/status interface for a
`scanned_ocr` family (step 1); born-digital families do not use it. The
extraction and source reconciliation steps below still apply.

Each treatment gets its own dataset ID and verified PDF page range. Never
infer boundaries or printed-page numbers from another volume.

- On first preparation, get the PDF with `flora_fetch()` (step 1), then
  confirm PDF, ID, treatment boundaries, and a
  **persistent** image directory outside the repository, by convention
  `../myflora_review/<id>`. Call
  `flora_review_prepare(id, pdf, pages, image_dir)`. It writes
  `raw/page_manifest.csv` and `raw/review_batches.csv` only once. Create the
  empty persistent image directory before preparing the queue. Do not use a
  disposable session scratch folder; images need to survive new chats.
  `pages` need not be contiguous: include plate or figure pages printed
  elsewhere in the volume (e.g. `c(8:12, 22)`).
- Never commit `raw/page_manifest.csv`, `raw/review_batches.csv`,
  `raw/review_handoff.md` or the page images. They are local review state; the
  manifest holds local paths. Record what was image-checked in `metadata.yml`
  (`sampling_strategy` and `notes`).
- When the task is done (every batch `verified`, step 11 QA passes, and
  `metadata.yml` records the image-checked pages), delete the three review
  files from `raw/`. Keep them while any page or batch may be reopened.
- On "continue", call `flora_review_next(id)` and
  `flora_review_render_next(id)` if its images are missing. Render only that
  batch, not the whole treatment. `flora_review_status(id)` summarizes the
  queue. Save a short next-chat snapshot with `flora_review_handoff(id)` after
  each batch. A read-only `next` call never advances review status. Use
  `flora_review_update()` to save page checks and batch decisions; never edit
  CSV state by hand.
- Check OCR text against page images and put **only image-checked text** into
  `raw/<Family>_transcription.txt` with `@page <pdf> <printed>` at each page
  turn. Every queued page needs exactly one marker, including a figure-only page
  (follow it with a `#` comment line); `flora_review_next()` rejects a checked
  page without one. Track image-checked printed-page mapping, transcription,
  headings, section boundaries, clauses and vouchers separately per page in the
  manifest. Record unresolved decisions in page `notes` or batch `blocker` (the
  handoff shows the blocker). Review the notes of the active batch when
  resuming; statuses are `not_started`, `in_review`, `blocked`, `verified`.
  Update flags only after completing the named check. Mark a batch `verified`
  only after every check is true on every page, no blocker remains, and its
  boundary is reconciled with the adjacent batch. Set `boundary_checked = TRUE`
  when this is complete. The queue rejects inconsistent verified flags.
- Rendering and OCR drafting are not verification. QA passing is not source
  reconciliation. The queue records progress; it does not implement
  transcription, OCR, segmentation, trait extraction, or vouchers for you.

### 3. Segment the treatment (G engine, B headings)

Use `flora_segment()` with a family-specific heading configuration; see
`assets/heading_config_examples.R` for Coode_2018 and Lim_2010. Verify the page
range, heading patterns, captions, sections and description starts for each
source. Checklist for the bespoke part:

- Which headings exist: family, genus, infrageneric groups, species,
  `subsp.`/`var.`, informal forms, "Excluded Species" and "Incompletely Known
  Species" sections.
- Running heads, bare page numbers, map and figure captions, caption fragments
  printed beside maps (`subsp. cuspidatus () and ...`).
- Wrapped key lines that look like headings (`subsp. ferrugineus` alone).
- A citation line followed by the description with no blank line; description
  detected by its first word, so extend `desc_start_re` (Lim_2010 needed
  `Bole`).
- Page turns inside a sentence (a new paragraph starts only after a sentence
  end).
- Descriptions that begin with a label ("Typical form") or give only
  differences (`Leaf:` / `Flowers:`), or are absent (differential paragraph
  only).
- Group membership from the group paragraphs. Do not guess: Coode_2018 placed
  *E. kunstleri* "still not certain" and *E. sp. nov.* "suggested" and gave
  neither a group copy-down.
- Count accepted species and infraspecific headings against the source before
  parsing. Numbered varieties may start `2a. var.` or `7b. var.`, and a valid
  heading need not cite `Fig.` or `Map`; inspect candidate lines in context.
  Use `cancel_header` or `ignore_header` for false matches rather than requiring
  a figure or map label. Check each block's sections; document any accepted
  taxon with no Description instead of silently dropping it.

#### TFSS segmentation

TFSS layout and fonts vary by volume; no TFSS PDF is a scan. Configure and
inspect each treatment; do not reuse a page range, heading regex, or page-number
offset from another family. Most TFSS files type "x" for the multiplication sign
(46 of 81), some use "×", so parsers must accept both. Their fonts are often
unembedded, so watch `bad_glyphs` for lost en dashes. Sapindaceae is evidence
for the checks below, not a template: its treatment occupied PDF pages 7--118,
had 60 species-level headings, and contained infraspecific headings.

- Establish the treatment's first and last **PDF** page from the running heads
  and printed page numbers in the text; `flora_layer_flags()` shows where the
  printed-page offset breaks. Look at the boundary page images only when the
  text is ambiguous.
- If using `flora_read_pdf_lines()`, set `running_head_re` for the volume
  header. For a transcription, remove running heads and bare page numbers while
  checking images. Do not let either become description text.
- In the 2007 electronic editions, figure plates are page images whose only
  text is a running head (sometimes garbled, "TREE FLORA OF SABOL. 3") and a
  stray roman page number ("vi"). `flora_layer_flags()` lists them as
  `low_text`; pass those PDF pages as `drop_pages` to
  `flora_read_pdf_lines()`, or the "vi" joins the paragraph across the
  plate (Soepadmo_2000, 17 plates, e.g. pdf 15 inside Castanopsis buruana).
- Four TFSS PDFs (Dipterocarpaceae and Thymelaeaceae, vol. 5; Cunoniaceae
  and Hernandiaceae, vol. 6) print every ";" as U+037E (Greek question
  mark) and every hyphen as U+00AD. `flora_read_pdf_lines()` reads U+037E
  as ";" (Ashton_2004: 7,121 of them; without it no piece splits on ";");
  pass `soft_hyphen = "-"` for these four only. In other PDFs U+00AD is an
  invisible break point ("out-side", Coode_2018) and must not become "-".
- Anacardiaceae (TFSS vol. 2) prints a private-use U+F020 after many "x"
  signs in sizes. `flora_read_pdf_lines()` reads it as a space
  (Kochummen_1996).
- Many PDFs (43 of the local FPM and TFSS files) print a minus sign U+2212
  for some range dashes ("sepals 4−5", "5(−6)"), and some print the letter x
  for the multiplication sign ("7−17 x 2−8 cm", Madani_1995 p. 324).
  `flora_norm()` reads both, except a minus sign between two words, so a build
  script needs no local replacement (Chai_2002 p. 344; Kochummen_1995,
  Kochummen_2000, Prance_1995, Soepadmo_2000 and Jones_1995 each carried one).
- A description interrupted by a figure page or a page turn after a sentence
  end restarts with an organ word ("Twigs ...", "Leaves ...") and is
  labelled "Unlabelled note". Relabel it Description when it follows one,
  and do not read its first sentence as the habit (Ashton_2004, 4 species).
  When the break falls mid-sentence, the first paragraph does not end with
  "."; join it to the next Description paragraph of the same block, keeping
  the line offsets for `flora_page_at()` (Kochummen_1996: family pp. 1--2,
  Swintonia acuta across a plate).
- `flora_segment()` joins a line ending "letter-" without a space. It drops
  the hyphen when the joined word occurs elsewhere in the treatment ("coria-
  ceous" -> "coriaceous") and keeps it otherwise, since it may be a real
  compound ("elliptic-oblong").
- Generic clause-parser row helpers are `flora_row()`, `flora_value_rows()`,
  `flora_count_rows()`, `flora_dim_rows()`, `flora_cat_rows()` and
  `flora_term_level()` in `flora_parse.R`. Bind the dictionary and
  dimension grabber in thin local wrappers (Adema_1996, Soepadmo_2000).
  `flora_grab_dims()` is the shared grabber for "a × b" and "a × b × c"
  sizes (the third part is thickness: `fruit_height`, `seed_height`); use
  it rather than writing another (Hou_2000, Beentje_2023).
  `flora_grab(x, keyword)` takes the first "2–4 cm long" for a keyword. Both
  take `part`, the dataset's value regex (`rng`), where it reads more ("up
  to"); every scripted parser uses them (#244).
- `flora_calendar()` in `flora_parse.R` reads the months of one flowering
  or fruiting clause as a 12-character `y`/`n` calendar ("throughout the
  year" or "year round" gives every month; "between March and May" is a
  span; a clause with no month gives `NA`). Every scripted parser uses it; add
  new wording to it with a test, not to a local copy.
- Treat figure and map captions as non-treatment text unless they supply a
  separately transcribed voucher. With `flora_read_pdf_lines()`, configure
  `caption_re` and `side_caption_re`, and inspect dropped lines;
  for transcriptions, exclude captions while checking images. Caption fragments
  can resemble `subsp.` or `var.` headings.
- Define separate header specifications for species, subspecies, variety and
  forma headings. Species headers set the current species; infraspecific
  headers must retain that parent so `flora_inherit_infraspecific()` can run.
  Count accepted blocks against the images before parsing; check keys, citations
  and figure labels for false matches as in the general checklist.
- TFSS treats non-tree taxa only as annotations in a key, some with a short
  description: 77 Ficus species and varieties (climbers, epiphytes, stranglers)
  in the key to Ficus species, and the climber genera Trophis and Maclura in the
  key to genera (Kochummen_2000). Match species headings by their number ("12.
  Ficus chaii ...") so these stay inside the key block, cancel `var.` headings
  that fall inside a key to species, and list the annotated taxa in
  `taxon_flags.csv`. Native species are scored in full
  (standing rule "Native species described only in a key"). Whole genera have
  only their habit scored, by hand in `raw/manual_rows.csv` (standing rule
  "Habit is scored for every taxon"):
  Annonaceae prints full genus descriptions of its eight climbing genera (about
  68 species) only inside the key to genera (habit scored at genus rank), and a
  species outside the region inside a key to species (not scored; Turner_2014
  question 3). Skip the key with a `key` heading so these annotations are never
  segmented as genus blocks. A key-only genus or species can also be missed
  entirely (Adema_1996 Cardiospermum and Dodonaea had no flag): list every name
  after a dot leader in the keys and check each is in `taxon_flags.csv`.
  Annotations in a key to varieties or subspecies under a species description
  are a separate case: kept as unmapped rows, not scored ("Infraspecific
  taxa").
- Segment with `flora_segment()` rather than flattening all treatment pages into
  one text string and slicing between species matches. Its line/page provenance
  and section handling preserve page turns and permit clauses in Ecology or
  other later sections to receive their actual page.
- Before parsing, save or inspect the paragraph table. Check every block has
  the intended rank and parent, captions and running heads are dropped, and
  Description, Ecology, Distribution and other labelled sections start and end
  correctly. Sample blocks at both page boundaries and near figures.

### 4. Parse descriptions (B, with G helpers)

Tiny family (about 1 to 3 taxa) or one taxon paper: create rows directly with
`flora_hand()` (Yao_2010 pattern), using the verified text source chosen
in step 2. A one-species family does not require hand transcription when its PDF
text layer is reliable.

**Any other family of flowering plants or gymnosperms: start with the shared
parser** (`scripts/flora_describe.R`; pilot, #414). Do not write a parser for
the family or copy one: the scripts of waves 1 to 8 hold 38 of them, and each
has to be maintained alone. The parser is not meant to read everything. Build a
family in three layers:

1. **Shared:** `own <- flora_describe_paras(desc_paras, dict)`. What it cannot
   place stays an unmapped row with its organ.
2. **The family's own words, as data:** terms added to `dict`, and rows added to
   `flora_asset("flora_organs.csv")` and `flora_asset("flora_routes.csv")`,
   passed as `organs` and `routes`. Example: "receptacle-tube" of
   Chrysobalanaceae, scored as `flower_tube_length`.
3. **Single clauses, typed:** what is still wrong or missing, with `taxon()` and
   `C()` from `flora_clauses.R`, passed as `hand`. One `C()` is one clause as
   the parser cut it; its rows replace those of the parser.

End the script with `flora_write_dataset(id, own, paras, traits, flags,
not_copied)`. It adds `raw/manual_rows.csv`, copies values from higher ranks
(step 5), gives varieties the values of their species, and writes `raw/` and
`data.csv`. `flags` has one row for each taxon that is not native (its `note`
goes on every value and its region stays blank) and for each name found only in
a key. `not_copied` (`block`, `trait`) bars a value that a taxon must not take.
`data/DeWilde_2018_2` is the model.

Then read every scored value against its clause, and every unmapped clause. In
the tests the parser found 86% of the values scored before, and about 6% of its
own values were wrong, mostly a size or a colour of something else in the
sentence (#414).

When a second family needs the same word, organ or route, move it into the
shared tables. Keep what only one family needs in that family's `raw/`, so that
the shared parser does not grow with every exception. In the PR, give the number
of code lines in `build_trait_data.R` and the rows added to each shared table.

**Ferns:** the shared parser found only 61% of the values of Lindsay_2020. Use
the Jaman_2020 pattern until fern words are added (#414).

In all of these, do not write a local copy of `flora_chunk_pages()` (page
of each clause), `flora_usually()` (a plain state beside a rarer one),
`flora_character_of()` (what an unscored clause is about),
`flora_split_position()` ("axillary, rarely terminal cymes": a commonness word
for each position) or `flora_leaf_hairs()` (hairy or glabrous from the two leaf
surfaces; `flora_finalise()` adds hairs on the midrib or veins). The shared
steps also read "(rarely white)" as an alternative (only in text without
numbers, so not "(rarely 5-lobed)"), "as small as 1.5 mm" and
"10+ florets" as minimums, and skip teeth and rows when counting, so write no
local step for these. Do not assign with `<<-`
(Jarl flags it): collect a scorer's rows with `flora_collector()`, walk chunks
whose organ carries over in a `for` loop (take the organ of a `;` piece from
its first chunk: matched on the whole piece, "petiole 8--30 mm long, glands
small" goes to the glands, Middleton_2011_2), and keep other shared state in an
environment made with `new.env()`.

Four things have no shared code, because the right answer depends on the
sentence (#363). Read them after the first run and add hand rows:

- a second size in a clause that is about something else ("stalks 2--12 mm,
  extending in fruit to 37 mm", *Ageratum conyzoides*, Beentje_2021 p. 21);
- "(elsewhere 4.5--34 x 5--24 cm)" in a species description, scored with no
  region and a note (*Premna tomentosa*, Bramley_2022 p. 159);
- fresh and dried sizes of one fruit (*Vitex gamosepala*, Bramley_2022 p. 197);
- "tube", "lobes" and "lips", which belong to the calyx or the corolla,
  whichever was named last (*Teijsmanniodendron*, Bramley_2022 pp. 183--192).

**Survey the phrasing before adding words, routes or hand rows.** Split the
segmented text into sentences tagged with taxon and section, grep keyword
families into a scratch file, and read that file: substrate and parasitism
(`epiphyt|lithophyt|parasit|host|haustor`), climbing
(`climb|liana|vine|scandent|twin|tendril|hook`), photosynthesis
(`chlorophyll|saprophyt|non-green|leafless`), clonality
(`clump|cluster|colon|stolon|sucker|thicket`), cues
(`rain|dry|flood|mast|gregarious`), phenology
(`deciduous|evergreen|throughout the year|mainly`), scent and pollinators
(`fragrant|scent|odour|pollinat|visit`), and comparisons
(`differs|similar|unlike|resembl`).

**Scoring rules.** The bespoke checklist (decisions that changed per family,
the mapping misfits, and the user decision or question behind each) is in
[`references/scoring_rules.md`](references/scoring_rules.md), grouped by
topic. Read the whole file before scoring; the
standing rules above apply first. Change it as for this file ("Changing this
skill").

### 5. Higher-rank values (G, with user rules)

- Review higher-rank descriptions even when species descriptions dominate. Use
  `flora_copy_down()` when unqualified, single-level `mode` rows from the
  family, genus or group description apply to members silent on the trait, only
  if every member that scores the trait includes the value. Never numbers.
  "Most", "many" and "in some" scope a statement and stop it, but a count such
  as "1(--many)-seeded nuts" does not (Ashton_2004), nor a limit such as "at
  most 1½x the length" (Vatica). The statement must name exactly one term,
  counting terms with no level: "symmetric or slightly oblique" is not "all
  oblique", and a statement naming a genus in brackets ("(Hydrocleys)") is not
  copied. The function catches "or"/"to" alternatives in a row's own clause. For
  a comma list, give each higher-rank row a `piece_text` column (its ";" piece):
  two or more rows of one trait from a piece with a list ending in "or" are
  alternatives and none is copied ("spirally arranged, distichous (...) or
  crowded", Soepadmo_2000 family). A list with only one scored chunk
  ("syconia ... solitary, in pairs or clustered" scored solitary, copied to 70
  Ficus species before the fix in Kochummen_2000) is not caught: check those in
  the parser. Nor is a list whose terms go to two traits ("Rhizomes erect,
  short-creeping or long-creeping": `erect` is a `stem_growth_habit`, the others
  a `rhizome_form`), which copied an erect rhizome to creeping species before
  the fix in Lindsay_2020 (*Adiantum*, p. 115): drop those rows from the
  higher-rank rows. The function checks this for the leaf arrangement only:
  "leaves opposite or in whorls or spirally arranged" (Middleton_2011_2, p. 14)
  gives `spiral` alone in `leaf_arrangement`, because the other two words are
  `leaf_phyllotaxis`, and is not copied. Two words for one level ("climbers or
  scramblers", *Anodendron*, Middleton_2011 p. 120) are one value, but the
  function rejects them: drop the second word from the text while copying (see
  `Middleton_2011`). A commonness word earlier in the piece also qualifies the
  unqualified chunks after it ("Bark generally greyish, smooth": smooth is not
  universal); set the row's `piece_qualified` column to TRUE and
  `flora_copy_down()` bars it. A qualified row that adds no level is not an
  alternative: Syzygium "leaves opposite, rarely subopposite or partially in 3s"
  scores `opposite` twice, so its `usually` row is copied (user, 2026-12-08,
  #273; the unscored "in 3s" does not stop it). Chunks before the word stay
  unqualified: "Leaves simple, entire, alternate, usually distichous" copies
  simple, entire and alternate (provisional, DeWilde_2018 question 11). Most
  specific rank wins (group, genus, family), counting every row that states the
  trait: when that rank's row is rejected, nothing is copied (genus Castanopsis
  "spirally arranged or distichous" stops the family "spirally arranged",
  Soepadmo_2000). `entity_measured` is part of the trait: male and female (or
  other entity) values are tested and copied separately, so give higher-rank
  rows the same `entity_measured` labels as the species rows.
  `attr(, "rejected")` lists agreement-test failures (`reason = "agreement"`)
  and statements naming an alternative (`"alternative"`); inspect it and
  preserve other ineligible clauses separately in the family's script.
- Do not copy a value for an organ to a species whose description says the
  organ is unknown or not seen in the region (Beentje_2023 question 12).
  `flora_copy_down()` does this for inflorescences, flowers, fruits and seeds,
  also for one sex ("Male inflorescence unknown"), when the clause is in
  `own_rows`, mapped or not ("Flowers unknown", Kiew_2002 p. 137). "Mature
  fruits unknown" stops nothing, because younger ones were seen.
- **Crowded or clustered leaves keep the arrangement of their genus** (user,
  2027-01-01). Both can be true: *Nyssa javanica* is "crowded toward the end of
  the twigs" in a genus with leaves "spirally arranged" (Yii_1995_2 p. 255).
  `flora_copy_down()` adds `spiral` (or `distichous`, ...) as a row of its own
  marked with its rank. AusTraits also lets the two stand together
  (*Terminalia*, `crowded spiral`).
- An exception that names a species stops the copy to that species: "axillary
  cymes, rarely flowers in fascicles (E. javanicus)" (Euonymus,
  Kochummen_1995_2 p. 114) copies nothing on the inflorescence to E. javanicus.
  Filter its copied rows in the build script.
- `flora_copy_down()` tests the position and the kind of `inflorescence_type`
  apart: "axillary racemes" states one of each, so both are copied; "axillary
  panicles or racemes" copies axillary only. A member that flowers on the trunk
  or old wood ("borne on the trunks", Cynometra ramiflora, Hou_2000) stops the
  position from being copied to any member.
- One printed term mapped to two levels ("tree ferns" -> `fern palmoid`,
  "tree palmoid") fails the single-level filter of `flora_copy_down()`.
  When the statement names no alternative, set `single_term = TRUE` on that
  higher-rank row: it is then copied when every member that scores the trait
  includes all its levels (provisional, Jaman_2020 question 7).
- A fruit type, or another character, that the flora states without a qualifier
  for a subfamily whose genera it lists by name is copied to those genera and
  their species, unless their own text says otherwise. Add a note with the
  subfamily and page, and set `rank_scored_from = family` (user, 2026-12-31).
  "Subfam. Cucurbitoideae ... Fruit a juicy or dry pepo. Fourteen genera occur
  in Peninsular Malaysia: ..." gives `pepo` to 12 genera, but not to *Coccinia*
  (berry) or *Hodgsonia* (drupe). "Fruits mostly capsular" (subfam.
  Fevilleoideae) is qualified and not copied (DeWilde_2012 question 3).
- Use `flora_inherit_infraspecific()` for `subsp.`/`var.` silent on a trait,
  except taxa described only inside a key ("Infraspecific taxa").
- Monogeneric family: both family and genus are copied down
  (`rank_scored_from` = `genus` or `family`; Yao_2010). If the family has no
  description of its own, ignore the family rank: the genus and species
  descriptions hold everything (CampbellGasis_1996).
- Keep unscored family and genus clauses (qualified, numeric, hedged,
  "most species") as unmapped rows at their own rank. Preserve scored
  higher-rank rows even when they fail the copy-down agreement test.

### 6. Unmapped records (G format, B content)

Every unscored description clause stays in `trait_data.csv` with a blank
`trait`, blank levels, `trait_value_raw` = verbatim clause, page, taxon rank
and `notes` = `UNMAPPED: <organ> | <character> | <detail>`, built by
`flora_unmapped_note(organ, character, detail)` (`flora_assemble.R`;
`flora_hand()`'s `un(raw, "organ | character", notes = detail)` calls it).
The format is fixed so `unmapped_terms.csv` can be compared across datasets:

- `<organ>` is required. Use `section` for a whole Distribution, Ecology,
  Uses, Conservation status, Taxonomy or Notes paragraph or sentence, with
  character `text` and the section name in `<detail>`. Never use a
  placeholder (`unknown organ`, `aside`): a clause with no organ label takes
  the organ of the sentence it opens (the first sentence is `habit`), and a
  parenthetical aside takes the organ of its piece.
- `<character>` is one of: `size`, `shape`, `colour`, `count`, `indumentum`,
  `texture`, `surface`, `venation`, `arrangement`, `persistence`, `armature`,
  `glands`, `fusion`, `branching`, `division`, `presence` (absence statements),
  `phenology`, `sex`, `description` (several characters, or none of these),
  `text` (section text). The list and its matching patterns are
  `flora_unmapped_characters`. An angle is `shape` ("narrowed into the
  petiole at a 20--50° angle", 27 Nooteboom_2010 taxa); put the angle
  wording in `<detail>`.
- `<detail>` holds everything else: candidate traits, hedges, out-of-region
  remarks, the wording of a multi-character clause. Free wording passed as
  the character is matched to one listed character (several or none:
  `description`) and moved to `<detail>`, so nothing is lost. An organ noun
  that only qualifies the character ("midrib relief", "lateral vein count",
  "domatia presence") does not count as a second character.
- A vein clause that gives a number of veins ("lateral veins 6--10 pairs",
  "12--18 per side", "with 8 lateral veins") is `count`, not `venation`.
  `flora_finalise()` applies this to every dataset, so a generator may pass
  `venation` for the whole vein clause.
- A lone organ-group label ("Flowers" from "Flowers: buds ...") is not a clause:
  drop it with `flora_label_only()`, but keep an organ named in a comma list
  ("Twig, petiole and leaf bud pubescent").
- Pass a generator's character hint as the character, not as `<detail>`
  under `description`, so a single-character hint gets its own summary row.
  A clause naming several characters keeps one row with `description`: it is
  not split into one row per character, because the verbatim clause cannot
  be divided without guessing which words belong to which character.

`flora_qa()` lists notes outside this format in `unmapped_note_format`.
A full description paragraph
is an interim review record, not proof that each clause was assessed: split
or mark its clauses as reviewed before calling the extraction complete. Keep
whole Ecology and Distribution paragraphs when no mapped trait applies
(altitude, habitat, soil, range, conservation status, uses). Do not split
compound text into guessed values. `raw/unmapped_terms.csv` is only the summary
(`flora_unmapped_summary()`); there is no `unmapped_values.csv`.
`config/traits.yml` changes are never made in a family branch: collect the
summaries and decide traits together.

### 7. Assemble `raw/trait_data.csv` (G)

Order: own rows, copy-down, inheritance, manual rows. Then
`flora_merge_duplicate_keys()`, optionally `flora_drop_redundant_ranks()`,
`flora_finalise()` (column order, `a--b` dashes in `trait_value_raw`,
`trait_value` and `notes`; `x` for multiplication in `trait_value_raw`;
`in_traits.yml` computed from `traits.yml`) and `readr::write_csv(na = "")`.
`flora_merge_duplicate_keys()` joins the words of `mode` rows that share a key
into one space-delimited value with repeated words removed, so a source term in
a merged row should be the level words, not a phrase. A key with one row keeps
its source term as written. Columns:

```text
taxon_name, taxon_rank, entity_type, rank_scored_from, commonness_qualifier,
population_region, form, entity_measured, trait, in_traits.yml,
trait_value_raw, trait_value, trait_value_clean, value_type, unit,
source_section, pdf_page, printed_page, notes, source_id
```

`scoring_certainty` (after `commonness_qualifier`) is added only when a hedged
claim is scored. `source_id` is filled for every row that cites another work
(never inferred by regex from `notes`).

### 8. Vouchers (B, hand transcription)

`raw/<Author_Year>_vouchers.csv`: types, types of synonyms and figure
specimens, transcribed by hand; citations are too irregular for regex
(`holotype?`, `n.v.`, barcode ranges, mixed sheets, `s.n.`). This is a separate
pass. Columns:
`taxon_name, specimen_status, institution_code, catalog_number, collector,
record_number, collection_date, locality, state, country, source_section,
notes`. Use one `specimen_status` vocabulary across datasets:
`holotype, isotype, lectotype, isolectotype, syntype, neotype, isoneotype,
figure specimen` plus `possible <status>` where the flora hedges. Dates ISO,
locality verbatim. One row per institution for isotypes. Flag inconsistencies
in `notes` (a type destroyed at Berlin, the same barcode cited twice, a
figure caption that contradicts the heading, as in Coode_2018 question 8).

### 9. `data.csv` (G)

`flora_make_data("<Author_Year>")` writes `data/<id>/data.csv` in long format:
`value` is `trait_value_clean` for numeric traits and the `y/n` calendars, else
the source term (`trait_value`) mapped by `substitutions:` in metadata;
`trait_scoring_method` comes from `rank_scored_from`
(`inferred_from_family|genus|species_group|species`). A taxon's own rows
(blank or `own` `rank_scored_from`) take the method of their own
`taxon_rank`: `inferred_from_family` for a family, `inferred_from_genus` for a
genus, else `inferred_from_species`. The value was read from that taxon's own
description. Check that no row in `data.csv`
has a blank `trait_scoring_method`; an empty scoring-method context can make
`dataset_test()` fail with an unnamed-column error. Unmapped rows stay out.
Do not use `convert-raw-data-file-into-data-csv`: floras stay long.

### 10. `metadata.yml` (B)

Edit directly. Copy the `metadata.yml` of the closest example dataset (table
above; it already follows house style), or start from
`traits.build::metadata_create_template()`. Replace every field it carries
from the other source, then check:

- `source.dataset` (keyed by the dataset ID): `bibtype: InBook`, the actual
  treatment author, `booktitle` (FPM Series I: Ferns and Lycophytes vol. N, FPM
  Series II: Seed Plants vol. N, or TFSS vol. N), editors, series, publisher,
  pages. Check the series in `assets/myflora_metadata.csv`: "vol. 1 (2010)"
  exists in both FPM series (NorEzzawanis_2010 is Series I, Malayan Forest
  Records No. 48; Lim_2010 is Series II, No. 49). Keep FPM and TFSS primary
  citations in separate datasets even for the same family. Add every cited work
  that rows take a `source_id` from (for example `Yii_1995`) as an item of the
  `source:` list (Kiew_2015). `dataset_test()` fails a `source_id` with no
  `source` entry, and a `source` entry no row uses.
- Cited works: never fill a field from memory (Prance_2012 did, for Prance
  & White 1988). Take each field from, in order: an entry for the same key in
  another `data/*/metadata.yml` (already checked); the treatment's own
  citation, which gives journal, volume, year and page ("Chua (J. Trop. For.
  Sci. 12 (2000) 377)"; copy them as printed, expanding only the journal
  abbreviation); `assets/flora_references.csv`, the reference lists printed
  in the local volume chapters (FPM fern Conspectus, History, Conservation;
  TFSS vol. 1), which back the "Reference: Holttum (1963b)" lines of fern
  genera but rarely the works family treatments cite; then an online lookup
  (Crossref, OpenAlex, BHL). A field none of these confirms stays out; list
  the work, the missing fields and where you looked in a `metadata.yml`
  question and under the PR notes.
- `dataset`: `data_is_long_format: yes`, `basis_of_record: preserved_specimen`,
  `life_stage: adult`, `entity_type: species`,
  `measurement_remarks: trait_value_raw` (the printed clause, the only place
  the database keeps the source's own words; #273), and a `sampling_strategy`
  describing the extraction. For a born-digital source, state that rows came
  from the PDF text layer, which pages were image-checked and why (step 2
  flags); this alone does not make the dataset provisional. For a
  `scanned_ocr` source, state whether rows came from the unchecked layer, an
  OCR draft checked against page images, or a fully image-checked
  transcription. In `notes`, identify pages or clauses still unchecked,
  provisional status, and whether a future born-digital copy could improve
  text accuracy, coverage or page provenance. Recheck against that copy when
  available; do not present a hypothetical copy as a prerequisite to using the
  current scan.
- `contexts`: `commonness_qualifier`, `population_region`, `entity_measured`,
  `trait_scoring_method`, plus `form` when forms are merged and
  `scoring_certainty` (`method_context`) when a hedged claim is scored. Declare
  every context actually used in `data.csv`, and no other: a listed context with
  no value fails `dataset_test()` with "not detected in context values: 'NA'".
- `traits:` entries use `unit_in: unit` for measured values and an appropriate
  `basis_of_value` (`measurement` for dimensions, `expert_score` for scored
  categorical values). Generate a draft once in the console from `data.csv`,
  paste it, keep no script. Use a literal block scalar for long free-flow
  fields, especially `notes: |` and `sampling_strategy: |`. Quote short
  `questions:` and `methods:` strings (YAML plain scalars cannot contain `:` or
  start with a quote); `yaml::read_yaml()` catches this before `dataset_test()`.
- `substitutions:` map source terms to levels (`trait_value` -> clean level),
  so mappings can change without re-extracting.
- `questions:` records only items requiring a curator or user decision, or an
  explicit confirmation. Do not add routine extraction facts, name-backbone
  status, or the absence of a field sampling design. Use consecutive keys
  (`question1`, `question2`, ...). Each question must state: the source wording
  or precise issue; affected taxon, trait and rows where relevant; the current
  treatment; and the decision requested. Include a source fix, uncertain
  mapping, accepted hedge, unresolved unmapped term, or out-of-range value only
  when it needs review. Keep a factual unmapped summary in `notes` or
  `raw/unmapped_terms.csv` instead.
- Never renumber or delete a question once merged: reviewers cite it as
  `<ID> qN` in `inst/notes/flora_questions/`. When the user answers one,
  keep it in `metadata.yml` and set its row in that folder's
  `decisions.csv` (`status = answered`, `answer`, `answered_by`,
  `answer_date`). Cite a question in a row's `notes` as `<ID> question N`,
  one question per citation, so the report can count the rows it affects.
- Use unquoted `.na` for absent optional metadata fields, not the literal string
  `'.na'`. The latter is data, not YAML null, and can make
  `process_flag_excluded_observations()` fail with an unnamed-column error.

### 11. QA and build checks (G)

1. `flora_qa("<id>")`, read every table. Duplicate keys, unknown traits, levels
   or values the build will exclude, numeric ranges and outliers, mixed units
   per trait, measurement misses, leftover en dashes, calendar length, core
   trait coverage, contexts, traits and `source_id` used in `data.csv` but
   missing from `metadata.yml`. `outside_allowed` converts each value to the
   trait's unit with `config/unit_conversions.csv`, as the build does; a blank
   `value_in_trait_unit` means no conversion exists and the build will fail.
   `dictionary_hits` lists dictionary terms found in unmapped description
   clauses, for traits the dataset never scores. Read its `organs` column: a
   hit on the trait's own organ is a clause the script missed
   (Kochummen_1995_2 first missed anther direction, ovule number and fruit
   opening).
2. `flora_dataset_test("<id>")`: quiet wrapper for
   `traits.build::dataset_test()`.
3. `traits.build::dataset_process()` (see `build.R` for the call): inspect
   `excluded_data`. Schema tests pass even when allowed-value mismatches exist.
   It also catches build failures after the schema checks. Yao_2010 was never
   processed.
4. Align taxon names (after `dataset_process()` passes; names stay as printed in
   `data.csv`). In a wave, skip this step: `align-taxonomy.yml` does it after
   the merge ("Rounds and parallel processing"). Otherwise follow "Add a new
   dataset's names" in `inst/notes/taxonomy/README.md`, passing the
   `dataset_process()` output as `database`: `build_align_taxon_names()` writes
   `taxonomic_updates` in `metadata.yml`; review every fuzzy and unmatched name,
   and fix or delete a wrong entry by hand (a fuzzy match that changes the genus
   is often wrong). Matching ignores authors, so also compare the author of each
   species heading with the matched name: a homonym can match exactly and be
   wrong (Andrews_2002 p. 17: *Ilex macrophylla* Wall. ex Hook.f. is
   *I. malayana*, but matched Blume's *I. macrophylla*, a synonym of
   *I. latifolia*). Do the same for genera, and check that each matched name is
   in the family of the treatment (Nooteboom_2013: *Davallia hymenophylloides*
   (Blume) Kuhn matched *Lindsaea pectinata*, in another family; Hovenkamp_2013:
   the fern genus *Belvisia* matched one in Lecythidaceae). Rerun
   `dataset_process()`, then `build_update_taxon_list()` adds the new aligned
   names to `config/taxon_list.csv`. Report unmatched names and the fuzzy
   matches kept. This step is best-effort. It needs the WCVP reference, and
   building it needs network access to `sftp.kew.org` and `api.gbif.org` (see
   "Environment" in the taxonomy README). If the reference cannot be built
   (network or permissions), do not wait: leave `taxonomic_updates` and
   `config/taxon_list.csv` alone and open the PR. State in its report that
   alignment was skipped and why (the error, or the refused host or command).
   The dataset lands with no `family` for its taxa; `check-pr.yml` lists them,
   and `align-taxonomy.yml` aligns them after merge.
5. Check completeness independently of schema tests: compare all accepted
   species and infraspecific headings, description and later sections, unmapped
   clauses, and type/figure vouchers against the source. Passing QA does not
   establish completeness. For the descriptions, take every number and every
   word of four or more letters, and list those that are in no row of that taxon
   (raw value and note). Organ labels ("Leaves:") are the only words that should
   remain. In DeWilde_2012 this found a lost clause ("seed including wing
   4--6(--7) cm long", *Zanonia*, p. 147): `distinct()` on the scored rows drops
   the text of a second clause that repeats a level. Leave repeated levels to
   `flora_merge_duplicate_keys()`, which keeps both texts.
6. Report: taxa, rows by mapped and unmapped, rows by `rank_scored_from`,
   exclusions, name alignments, numbered questions.

## Rerunning processed datasets for a new trait

`scripts/flora_rerun.R` has `flora_unmapped_find(pattern)`, which searches
the unmapped rows of every flora dataset, and `flora_rebuild(ids)`, which
reruns `build_trait_data.R` and `flora_make_data()` for each dataset and
reports failures. Find the cheapest case that holds for the new trait:

1. **Only the level changes.** The term is already scored: edit
   `substitutions:` in each `metadata.yml`. No rebuild.
2. **The clauses are parsed but unmapped.** `flora_unmapped_find()` returns
   them. Add dictionary rows (own commit), then `flora_rebuild()`. Parsers
   resegment from the source, so fetch missing PDFs first (`flora_fetch()`).
3. **The text is kept but needs reading** (Ecology, annotations, remarks):
   take taxon, page and text from `flora_unmapped_find()` and add
   `raw/manual_rows.csv` rows. No PDF needed.
4. **The text was never kept** (keys, captions, nomenclature are skipped).
   Read the PDF, and keep that text as unmapped rows this time, so the next
   rerun is case 2 or 3. Habit of undescribed taxa was this case
   (2026-11-04).

Keep this true for every family: each statement that could carry a trait
reaches `raw/trait_data.csv`, mapped or unmapped. `trait_data.csv` is then
the searchable index of the floras, and new traits rarely need the PDFs.
For a trait that touches many datasets, use one branch, one commit per
dataset, and check `git diff --stat data/` after `flora_rebuild()`.

## Upstream trait requests

Characters with no trait in `config/traits.yml` are ranked and sent to the
APD maintainer from `inst/notes/upstream_traits/` (read its `README.md`).
Do not edit that folder on a family branch; parallel branches would
conflict on its generated files. Write each such character as an unmapped
note (`flora_unmapped_note()`), so it reaches the ranking.

After a wave of families merges, on one branch from `origin/main`:

1. `quarto render inst/notes/upstream_traits/requests.qmd`.
2. Paste the stub rows from the render log into `decisions.csv` and fill
   them in.
3. Rerun, commit the folder, and open a PR. The PR body lists new
   proposals and the count of `existing` pairs still unmapped.

When upstream adds a trait, `requests.md` lists it under "Already in the
APD". Copy `config/traits.yml` in, then map it with the previous section.

## Known inconsistencies (do not repeat)

| Observed | Do instead |
| --- | --- |
| Segmenter, helpers and dictionary copied into each family (Lim 2,068 lines vs Coode 1,551) | source `scripts/`, keep terms in the dictionary CSV |
| Coode and Lim use the layer or a transcription depending on the PDF; the decision was not written down | steps 1 and 2 |
| Source repairs buried in `norm()` regexes (Coode, Lim) or typed into rows (Yao) | `raw/source_fixes.csv` |
| Mixed dashes in source text | `flora_finalise()` normalizes numeric ranges in `trait_value_raw`, `trait_value` and `notes`; check other text columns separately |
| Unmapped records were inconsistent (fixed 2026-10: all four keep rows in `trait_data.csv`) | step 6 |
| Duplicate keys: 23 Coode pairs (same value from two ranks), Yao failed `dataset_test()` | `flora_drop_redundant_ranks()`, `flora_merge_duplicate_keys()`, QA table |
| `source_id` set by regex on `notes` (Coode, Lim); Coode cites `Corner_1988`, `Roubik_2006`, `Ng_2014` with no `source` entry | `source_id` column, QA table, add the sources |
| `manual_rows.csv` columns differ (Coode has no `rank_scored_from`) | same columns as `trait_data.csv` |
| Voucher vocabulary differs (`illustrated specimen` vs `figure specimen`; `possible type`) | one vocabulary, step 8 |
| Hedged statements scored in Yao, skipped in Coode | scored with `scoring_certainty` from 2027-01-02 ("Hedges" in `references/scoring_rules.md`) |
| `flora_merge_duplicate_keys()` dropped repeated words from single-row values (Adema_1996 calendars "July to November January"; fixed 2026-10) | rerun the build script; single rows now keep their term |
| `flora_qa()` compared values with `traits.yml` ranges in the source unit (false flags for mm values of cm traits; fixed 2026-10) | trust `outside_allowed`; it converts units |
| Shared dictionary mapped glabrescent to glabrous ahead of the Adema_1996 blocking rows (fixed 2026-10) | glabrescent is never scored |
| Values outside `traits.yml` levels or ranges reach `excluded_data` (Coode 6 terms and 2 ranges, Lim 3 terms) | QA lists them before the build; record as questions, change `traits.yml` centrally |
| One trait with mixed units (Coode `fruit_length` cm/mm; Lim DBH cm/m) | expected; check `unit` per row, QA lists them |
| `dataset_process()` not run (Yao) | step 11 |
| Optional metadata used quoted `'.na'`, so it was parsed as a literal string and broke exclusion handling | use unquoted `.na`; run `dataset_process()` as well as `dataset_test()` |

## Single taxon-description papers

Rare; not part of the flora programme. Do not let this section shape
family-treatment rules. Same workflow with `flora_hand()`, plus: read the
whole paper (introduction group statements, description, diagnosis,
phenology, distribution and habitat, notes with subpopulation variation,
figure captions). Unlike in floras, score from the key what the description of
a taxon lacks, from its own line and the lines it shares, as for a species
described only in a key (standing rules; user, 2027-01-02, the AusTraits rule
for papers). Skip pure
comparisons ("much hairier than H. basaltica"); they cannot be scored for
either taxon. When the paper's diagnosis disagrees with its description, keep
the description and put the disagreement in `notes`. Values that apply through
a genus or group statement use that `rank_scored_from`; never copy hedged
statements. Extent of occurrence, linear range and population size are not
traits; mention them in the report.

## Rounds and parallel processing

A wave is a set of family PRs, then one follow-up PR with one full rebuild
(user, 2027-01-01, after wave 7). The parent issue lists the PRs, and one
follow-up issue collects the script and dictionary points of all of them. Each
session adds its points there when it ends, and reads the list before it
starts. Changes to the text of this skill go in the family PR itself.

**Family PRs.** One agent and one branch per issue, from
`.github/prompts/extract-flora.md`. Treatments of 45 pages or fewer share an
issue and a PR: up to four, about 100 pages together (user, 2026-12-22).
Completion requires the source reconciliation in step 11, not just
`dataset_test()` passing.

- Families in one wave can run in parallel. Each extraction needs only its own
  PDF, so it can run in the cloud. Work that rebuilds other datasets
  (`scripts/`, the dictionary) needs every PDF, so it runs locally.
- Two local families at once need a worktree each, with junctions to the main
  clone's library and PDFs. From the worktree:
  `cmd /c mklink /J .uvr <main clone>\.uvr`, and the same for
  `inst\extdata\myflora` (create `inst\extdata` first). Remove both junctions
  with `cmd /c rmdir <link>` before removing the worktree, or the originals can
  be deleted.
- One full `flora_rebuild()` at a time on a computer, with no skill tests or
  database build beside it: it uses half the cores for half an hour or more
  (#311). Do not run `pre-commit` or commit while `build.R` runs: it sets
  unstaged files aside, and on Windows it failed on the open files and dropped
  new rows of `config/taxon_list.csv` (wave 7). So local families that run in
  parallel do not rebuild. They keep new dictionary terms in their own script
  and list them under "Skill issues not fixed"; the follow-up PR adds them.
- Before a wave starts, ask the user to archive the last wave's finished
  sessions: each holds about 270 MB of memory.
- Each family PR branches from `origin/main`, not from another open PR, so the
  PRs merge in any order. They leave `config/taxon_list.csv` alone (step 11.4):
  in wave 7 it conflicted in almost every merge. After a merge,
  `align-taxonomy.yml` aligns the new names and opens a PR. An open family PR
  merges `origin/main` and regenerates `build.R` before its own merge.

**Follow-up PR.** After the wave's families merge, one local session works
through the follow-up issue: fix what is general, review the diff, run the full
`flora_rebuild()`, and give everything left a home (**DEFER**: this file's open
questions, an issue, or a `metadata.yml` question). It also renders the three
reports (`inst/notes/`).

**Next wave.** Start it when the follow-up PR merges.

## Changing this skill

This skill is evolving family by family toward a general, stable workflow for
all FPM and TFSS treatments. An agent processing a family may edit `SKILL.md`,
`references/`,
`scripts/` and `assets/` here when the family exposes a gap or an error.

- Each change should make the next family easier, not just this one. Put
  family-specific handling in that family's `raw/` files (build script,
  heading configuration, `source_fixes.csv`).
- Put a scoring rule (how a clause becomes a value or an unmapped row) in
  `references/scoring_rules.md` under its topic, and a note for agents only
  under "Agent notes". Keep every other rule in `SKILL.md`.
- Prefer generalising or merging an existing rule over adding a new one. Remove
  or rewrite a rule that a new family contradicts, and say so in the commit.
- Do not change a standing rule (user decision). Propose the change in the PR.
  Mark a new rule `provisional (<ID> question N)`, with a matching question in
  that dataset's `metadata.yml`, until a second family confirms it; then drop
  the marker in a `confirmed` change.
- Never edit `config/traits.yml` from a family branch.
- In a wave, leave changes to `scripts/` to the follow-up PR, unless no
  workaround in `raw/` is possible: parallel families would conflict, and each
  change costs a full rebuild.
- Commit each logical change separately from data commits, with the prefix
  `skill:`. The commit body states the problem, the evidence (taxon and page)
  and the change. Dictionary additions get their own commit.
- Before the full rebuild, review your own diff of `scripts/` and `assets/`
  (Claude Code: `/ponytail-review`, where installed). Try each new step on
  clauses it must not touch ("cymes 3-flowered, bracts 3-lobed"), check that
  each new function and dictionary row has a use in the data, and delete the
  local copies that it replaces. In wave 7 this found one bug and six smaller
  points, but only after 66 of 77 datasets were rebuilt, so the rebuild had to
  start again (#363).
- After changing `scripts/` or `assets/`, run `scripts/test-flora-*.R`, then
  rerun `raw/build_trait_data.R` and `flora_make_data(id)` for every other
  `data/<id>/` built with these scripts (`flora_rebuild()`, "Rerunning processed
  datasets for a new trait"). It runs `workers` builds at once (default: half
  the cores; lower it if memory runs short). From the shell:
  `uvr run .github/skills/extract-traits-from-floras-my/scripts/flora_rerun.R`
  (append `-- <id> ...` for some datasets) prints `git diff --stat` and the
  count of added and removed copied-down rows (`rank_scored_from` set) by trait,
  against `HEAD`, per dataset, and exits non-zero if a build fails;
  `flora_qa.R -- <id>` runs QA and the dataset test the same way. A change to
  `SKILL.md` or `references/` alone needs no rebuild. For a dictionary-only
  change, first rebuild only the datasets whose kept text has the term, mapped
  or not: `git grep -liE "<term>" -- 'data/*/raw/trait_data.csv'`. Correct the
  term until their diffs are right, then run one full rebuild before the PR.
- A new word also needs a `substitutions:` entry in the `metadata.yml` of each
  dataset that has it ("straw-coloured" -> `yellow`, *Leptonychia caudata*,
  Wilkie_2011). Without it the build drops the value as "Unsupported trait
  value" and every test still passes: compare `excluded_data` before and after.
  A taxon that loses all its rows also needs its `taxonomic_updates:` entry
  removed.
- Do not rebuild unchanged `main` first: the committed files are the baseline.
  If the full rebuild changes a dataset you cannot explain, rebuild that dataset
  alone with the scripts and dictionary of `origin/main`. The same diff there
  means that your change did not cause it.
- After the full rebuild,
  `git diff --stat data/` must show no changes outside the current family;
  explain any intended change in the commit, otherwise revert. A new or widened
  dictionary term also matches family and genus text, and copy-down then spreads
  it to every member: read each added row with `rank_scored_from` set before
  accepting the diff (the AusTraits sister skill copied a habitat word to 505
  Grevillea species this way). Report datasets that could not be rebuilt (for
  example a missing local PDF).
- In PR and issue bodies, give the plain term first, then the code name in
  backticks on first use, and link the glossary once (README "Plain terms in
  writing"). Use the glossary's pairings; add a missing term there.
- List every change in the PR under "Skill changes made" (file, change, kind:
  `new`, `generalised`, `confirmed` or `removed`, reason, evidence, regression
  result) and unfixed problems under "Skill issues not fixed". Explain each
  unfixed problem in a few plain words with one short example from the flora, so
  the user can decide without opening another page.

## Open questions for the user

This is the register of undecided skill questions; the GitHub issues that raised
them are closed. Every item is a **DEFER**. When a family meets one of these
cases, apply the current treatment, record a metadata question, and list it
under "Deferred" in the PR; do not stop to ask. When the user decides, change
the rule and delete the item here. Rules marked `provisional (<ID> question N)`
are tracked by that marker
(`grep -n provisional SKILL.md references/scoring_rules.md`), not listed here.

- **Kiew_2015 questions 4, 17, 18 and 19** settle the aquatic,
  cultivated-plant and pollinator rules in step 4.
- **Values per subspecies inside a species clause** ("10--15 x 6--10 cm
  (subsp. agamii) or ... (subsp. diminuta)", Shorea agamii p. 220,
  Ashton_2004). Now unmapped. Options: route each value to the named
  subspecies as its own rows (blocking inheritance of that trait), or keep
  unmapped (#171).
- **Indumentum sentences listing several organs** ("Twig, inflorescence, petiole
  and leaf bud persistently pubescent", about 700 Ashton_2004 rows, question 10;
  "Twigs, buds and stipules with dense rusty stellate hairs", Pterospermum p.
  368, Wilkie_2011). Now unmapped. Options: split into `stem_hairs` and
  `leaf_hairs_adult_leaves` when the organ is listed and the hairs are
  persistent, or keep unmapped (#171). The AusTraits sister skill copies such a
  sentence into each listed organ's sentence and reads only hairs from it
  (Chinnock_2007_2). **DEFER** (user, 2026-12-22): ask the botanists first; wave
  5 leaves these sentences unmapped. A sentence for the whole plant, "Parts
  glabrous." (96 Ashton_2011 species), is scored as `stem_hairs` and
  `leaf_hairs_adult_leaves` = glabrous; "Young parts glabrous" and "Exposed
  living parts ... hairy" stay unmapped (provisional, Ashton_2011 question 3).
- **Caudate, cuspidate and tapering** have no level: `leaf_apex_shape`
  lacks caudate and cuspidate, and a "tapering" base may be cuneate or
  attenuate (Sterculia cuspidata, S. stipulata, Wilkie_2011). Now
  unmapped. Options: map caudate to `acuminate` and cuspidate to
  `apiculate`, or ask upstream for the levels.
- **Scabrid, lepidote, epilose** have no hair level (Ashton_2004
  "cream-lepidote below": peltate scales). Now unmapped or blocked.
  Decide whether, and to which levels, they map (#171).
- **"As in var. X"** in an infraspecific description ("Inflorescences and
  flowers as in var. brandiana", S. crassipes var. crassipes p. 240,
  Nooteboom_2010 question 9). Now the species values are inherited.
  Options: copy the named sibling's values for the named organs, or keep
  inheriting (#190).
- **Glomerule and fascicle** have no `inflorescence_type` level (S.
  glomerata, S. fasciculata, S. tricoccata, Nooteboom_2010; a blocking
  fascicle row exists). Options: leave unmapped, or map fascicle to `head`
  (#190).
- **Trait candidates with no unmapped organ + character pair**, so not in
  `inst/notes/upstream_traits/decisions.csv`: canopy position (emergent,
  main canopy, understorey; Ashton_2004), aril division (entire,
  laciniate) and perianth split depth (DeWilde_2018), seed storage
  behaviour, a dried-colour context (Turner_2014 question 2), hypanthium
  shape and flowering interval in years (Koompassia excelsa, Hou_2000), and
  a `flower_bract_length` minimum below 1 mm (DeWilde_2018 question 8,
  Nooteboom_2010 question 10). Give them a pair (an unmapped note) or
  raise them upstream by hand (#171, #177, #183, #188).
- **"Semi-inferior" ovary** (8 genera of Celastraceae, many only sunk in a
  disc). Now half inferior in Kochummen_1995_2 only, not in the dictionary
  (its question 1). Options: half inferior everywhere, or superior when only
  the disc surrounds the ovary (#294).
- **Calyx joined only in bud** ("connate in bud, rupturing into 2--3 segments",
  Pinard_2002 p. 107). Now scored as joined (its question 2). Options: keep, or
  score the open flower (#294).
- **Cataphylls** at the base of an inflorescence ("Cataphylls triangular, 5--7 x
  3--4 mm", Pinard_2002 p. 107). Now unmapped (its question 7). Options: score
  as bracts, or ask upstream for a trait (#294).
- **Carpel number of a partly divided ovary** ("partially 3--4-locular at base",
  "stigma shortly 3-lobed"). Now counted from the stigma lobes in Olacaceae
  (question 1 of Tipot_1995 and Phoon_2012). Options: keep, or count locules
  only (#294).
- **A calyx as the only perianth whorl** (Tawan_2004 question 1). Now its lobes
  are scored as perianth merism and measured as sepals (`entity_measured =
  calyx lobe`), and its tube length is unmapped. Settled by: a botanist (#303).
- **Scales in the flower** ("petaloid appendages" of Gonystylus, Tawan_2004
  question 2). Now unmapped. Options: petals, or a new trait (#303).
- **A stalk's one size with no dimension named** ("petioles 5--10 mm",
  Barringtonia augusta, Prance_2012_2 question 4). Now scored as the length,
  with a note. Options: keep, or leave unmapped (#303).
- **Side veins "almost perpendicular"** to the midrib (Middleton_2004 question
  6). Now scored as perpendicular there, unmapped in Turner_2014. Settled by:
  the maintainer (#303).
- **A one-chambered ovary** in Cornaceae and Alangiaceae (Chung_1995 question
  1, Berhaman_1995_2 question 2). Now scored as one carpel. Settled by: a
  botanist (#303).
- **Numbers and units missing from the electronic Ulmaceae text**
  (Soepadmo_1996 questions 1 and 2). Now the lengths are scored and mm is
  taken from the key. Settled by: the printed 1996 volume (#303).
- **Alangium names.** Berhaman_1995_2 has varieties of A. javanicum that
  DeWilde_2021 treats as species, and another A. kurzii. Now kept as printed.
  Settled by: a taxonomist (#303).
- **Corolla length in bud, calyx rim length** (DeWilde_2021 questions 1 and 2).
  Now unmapped. Settled by: a trait from AusTraits (APD), or a botanist (#303).
