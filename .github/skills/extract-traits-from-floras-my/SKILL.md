---
name: extract-traits-from-floras-my
description: Extract or resume trait data from Malaysian Flora family treatments (FPM, TFSS). Use when given family PDFs, asked to process or continue a family, or asked for extraction status. Covers resumable page-image review, transcription, segmentation, trait extraction, vouchers and QA. Single taxon-description papers are a rare side case.
---

# Extract traits from Malaysian floras

People start from [`README.md`](README.md): the commands in order and a
glossary of the terms used here.

One family treatment becomes one dataset `data/<Author_Year>/`. Treat FPM
and TFSS treatments as separate sources and datasets, even when they cover the
same family: different authors require distinct source citations. Use each
treatment's own author and year as its dataset ID; drop hyphens from the
surname (`CampbellGasis_1996`), because `build_setup_pipeline()` turns the ID
into R object names; if IDs collide, agree on
distinct IDs before writing data. Process one family at a time; report results
after each unless the user requests a pause. Process a large family in one
run; stop partway only when the prompt or the user asks for a pause
(Soepadmo_2000 processed 100 species in one run).

- **Branch.** A prompt that names a branch after the dataset ID applies to
  local work. Cloud agent sessions (Claude Code on the web, Copilot) are pinned
  to a harness-assigned branch such as `claude/happy-bardeen-tk22fm`: use it,
  note it in the PR, and do not treat it as an "existing branch" stop.
- **Do not run `build.R`** unless the user or the prompt asks (for example
  an overlap check). Per-dataset checks (`dataset_test()`,
  `dataset_process()`; step 11) are enough.
- **Regenerate `build.R` for a new dataset** with
  `uvr run .github/scripts/setup_pipeline.R`, and commit `build.R` and
  `remake.yml`. CI fails a PR whose new `data/<id>/` leaves them out of date.

Worked examples, all in this repository:

| Dataset | Family | Source | Shows |
| --- | --- | --- | --- |
| `data/Coode_2018` | Elaeocarpaceae, FPM vol. 7 | born-digital PDF, 59 taxa | scripted parser, groups, infraspecific taxa, informal forms, excluded species |
| `data/Lim_2010` | Araucariaceae, FPM vol. 1 | scanned PDF, hand transcription, 2 taxa | transcription workflow, conifer organs, genus over family |
| `data/Yao_2010` | Pentaphylacaceae, FPM vol. 1 | scanned PDF, 1 taxon | `flora_hand()`, monogeneric copy-down, hedges |
| `data/NorEzzawanis_2010` | Cibotiaceae, FPM ferns vol. 1 | born-digital PDF, 1 taxon, hand-scored pieces | ground fern (`fern`, not `fern palmoid`); monogeneric family with no description; tripinnatifid lamina; rebuilt 2026-11 to the fern rules |
| `data/Hughes_2013` | Memecylaceae, FPM vol. 4 | born-digital PDF, image-checked transcription | **PROVISIONAL** for two curator questions in its `notes`; its `source_fixes.csv` repairs are typos in the published text, not OCR slips |
| `data/Kochummen_1995` | Burseraceae, TFSS vol. 1 | 2007 electronic text (unembedded fonts, no scan); scripted parser, 59 taxa | first TFSS parser; infra annotations under a species description; single-infra taxa; family exceptions by hand; missing-dash source fixes |
| `data/Berhaman_1995` | Bignoniaceae, TFSS vol. 1 | 2007 electronic text, 5 described taxa | `flora_hand()` for a multi-genus family; hand copy-down table; single-infra taxon; undescribed species and key-only genus flagged |
| `data/Kiew_2015` | Nymphaeaceae, FPM vol. 5 | born-digital PDF, 5 taxa | `flora_hand()` with `ext()`; aquatic habit; cultivated plants; pollinators; several secondary sources |
| `data/Wong_2010` | Selaginellaceae, FPM ferns vol. 1 | born-digital PDF, scripted clause parser, 35 taxa | first lycophyte; leaf kinds in `entity_measured`; genus copy-down with no family description; differential-only varieties |
| `data/Cheek_2012` | Nepenthaceae, FPM vol. 3 | born-digital PDF, 10 species, hand-scored pieces | climbers; hand rows keyed to comma pieces so every unscored piece stays unmapped; named hybrids; values cited in genus paragraphs |
| `data/Soepadmo_2000` | Fagaceae, TFSS vol. 3 | 2007 electronic text, scripted clause parser, 100 species | large family in one run; plate pages dropped; line-break hyphens rejoined; cupule is not the fruit; per-surface leaf hairs; family statements naming genera not copied |
| `data/Prance_2012` | Chrysobalanaceae, FPM vol. 3 | born-digital PDF, scripted clause parser, 14 species and 5 subspecies | species and subspecies descriptions both scored; differential-only subspecies inherit; `(elsewhere ...)` asides dropped; receptacle tube; cited Ecology observations |
| `data/Beentje_2023` | Pandanaceae, FPM vol. 10 | born-digital PDF, scripted clause parser, 50 species | first monocot; syncarp is not the fruit; palmoid growth forms; cultivated and not-native taxa scored with notes; hand rows for clauses whose subject is two chunks back |
| `data/Prance_1995` | Chrysobalanaceae, TFSS vol. 1 | 2007 electronic text, scripted clause parser, 15 species | subspecies only in a key with annotations; labels after the clause ("cordate at base"); receptacle is not the flower; inflorescence kind and position scored apart; figure specimens from plate captions |
| `data/Kiew_2010` | Balanophoraceae, FPM vol. 1 | scanned PDF, every page image-checked through the review queue, 7 taxa | `flora_hand()` for a leafless root parasite; male and female organs in `entity_measured`; "Fruits and Seeds unknown" blocks copy-down; genus Ecology values scored on named species |
| `data/Jaman_2020` | Cyatheaceae, FPM ferns vol. 3 | born-digital PDF, 21 species, hand-scored pieces | tree ferns; fern rules confirmed; pinnae, pinnules and lobes as leaflets by `entity_measured`; multi-level family value copied by hand |
| `data/Jones_1995` | Rutaceae, TFSS vol. 1 | 2007 electronic text; transcription drafted from the layer; chunk parser after Adema_1996, 43 species | key-only genera and cultivated species flagged; in-key varieties scored; copy-down skips alternatives; dispersal from Ecology by hand |
| `data/Kochummen_2000` | Moraceae, TFSS vol. 3 | 2007 electronic text, scripted clause parser after Soepadmo_2000, 99 species and 5 single-infra taxa | figs and syncarps are not fruits (colour only); 77 Ficus taxa annotated only in the key not scored; stranglers as hemiepiphytes; genus Ecology pollinator copied down |
| `data/DeWilde_2018` | Myristicaceae, FPM vol. 7 | born-digital PDF, scripted clause parser after Prance_2012, 65 species and 24 infraspecific taxa | unisexual flowers described by their buds; fused anthers counted; aril and pericarp; hair lengths inside organ clauses; single-infra taxa carry the description; Sinclair-cited organs get `source_id` |
| `data/Hou_2000` | Leguminosae-Caesalpinioideae, TFSS vol. 3 | 2007 electronic text, scripted clause parser after Ashton_2004, 42 species and 6 infraspecific taxa | compound leaves (leaf vs leaflet sentence, leaflet pairs, bipinnate pinnae); pods; subfamily as the family rank; key-only genera; varieties in a key inherit |
| `data/Ashton_2004` | Dipterocarpaceae, TFSS vol. 5 | 2008 electronic text (";" as U+037E), scripted clause parser after Soepadmo_2000, 267 species and 40 subspecies | largest family so far, one run; nut is the fruit, calyx wings unmapped; subspecies in key annotations inherit; descriptions split by figure pages; family Ecology by hand |
| `data/Nooteboom_2010` | Symplocaceae, FPM vol. 1 | scanned PDF, OCR draft cleaned by script and every page image-checked, scripted clause parser after Prance_2012, 22 species and 18 infraspecific taxa | single-variety species carry the description at variety rank; varieties with no description inherit; calyx lobes as sepals; comma lists of alternatives not scored; a Singapore-only species flagged |
| `data/Turner_2014` | Annonaceae, TFSS vol. 8 | born-digital PDF, scripted clause parser after Ashton_2004, 160 species | monocarp is the fruit; colours on drying not scored; outer and inner petals by `entity_measured`; climbing genera annotated in the key to genera not scored; male and female flower sentences |
| `data/Ng_2002` | Ebenaceae, TFSS vol. 4 | born-digital PDF, scripted clause parser after Turner_2014, 75 species and 16 varieties | one genus; varieties described in the key to varieties scored; calyx lobes as merism; intramarginal vein by the key's definition; fruit calyx is not the fruit; unknown male or female flowers block copy-down |
| `data/DeKok_2023` | Ebenaceae, FPM vol. 10 | born-digital PDF, scripted clause parser after Ng_2002, 63 species and 9 varieties | FPM counterpart of Ng_2002; "Leaves:" and "Male flowers:" pieces; chunk parts (tube, lobes, apex, base); corolla tube and lobes measured apart; collection months from Ecology; one local variety described under the species |
| `data/Chai_2002` | Sapotaceae, TFSS vol. 4 | born-digital PDF, scripted clause parser after Wilkie_2011, 118 species, 2 cultivated species described in keys, 4 varieties | sepal whorls by `entity_measured`; stipule presence and size; pericarp as the fruit surface; latex and seed scar unmapped; incompletely known species kept unscored |
| `data/Mabberley_2007` | Meliaceae, TFSS vol. 6 | born-digital PDF, scripted clause parser after Ng_2002, 126 species and 15 subspecies | compound leaves with lateral leaflets per side as pairs; scales not hairs; subspecies in keys to subspecies scored; genus rows reviewed before copy-down; planted genera described only in the key to genera; split decimals in the text layer |
| `data/Ashton_2011` | Myrtaceae s.l., TFSS vol. 7 | born-digital PDF ("×" as U+0001, or U+0003 in italics), scripted clause parser after Chai_2002, 197 species and 38 infraspecific taxa | 170 Syzygium in one run; average-then-range sizes; flower buds measured, not flowers; calyx lobes as merism; "Parts glabrous"; twig cross-section as stem shape; keys to subspecies with couplet-only descriptions; unnamed and unconfirmed species not scored |
| `data/DeWilde_2000` | Myristicaceae, TFSS vol. 3 | 2007 electronic text, scripted clause parser after DeWilde_2018, 110 species, 25 subspecies, 20 varieties and 2 formae | TFSS counterpart of DeWilde_2018 (same first author, separate source); unlabelled blade piece in the leaf sentence; key-to-varieties annotations scored and inherited; formae as a rank; "dry pericarp" is not fleshiness; flower pedicels scored; months from Ecology |
| `data/Wilkie_2011` | Sterculiaceae s.l., TFSS vol. 7 | born-digital PDF ("×" printed as U+0001), scripted clause parser after Turner_2014, 48 species and 5 varieties | follicles and samaroid carpels as fruitlets; apetalous flowers (calyx lobes as sepals and merism); anthers of the androgynophore counted; trifoliate and palmately compound leaves; species described only through their one variety; varieties in a key to varieties; key-only climber, shrub and herb taxa |

Treat the first four as precedents, not completeness benchmarks: Lim, Yao and
Nor-Ezzawanis cover only 1--2 taxa. Coode and Lim still have copied parsers and
inline source fixes. Only Lim, Yao, Kiew_2010 and Nooteboom_2010 are scanned.
Hughes was transcribed from page images before its PDF was found to be
born-digital; born-digital sources no longer need that (step 2).
NorEzzawanis_2010 was too, and was rebuilt from the text layer in 2026-11.

## Resumable scanned-source review

Source `.github/skills/extract-traits-from-floras-my/scripts/flora_review.R`
from the repository root. This is the small prepare/next/status interface for a
`scanned_ocr` family (step 1); born-digital families do not use it. The
extraction and source reconciliation steps below still apply.

Each treatment gets its own dataset ID and verified PDF page range. Never
infer boundaries or printed-page numbers from another volume. The user can say
"continue <id>" in a new chat; read only its `raw/review_handoff.md`, manifest,
and next batch, not old chat history.

- On first preparation, get the PDF with `flora_fetch()` (step 1), then
  confirm PDF, ID, treatment boundaries, and a
  **persistent** image directory outside the repository, by convention
  `../myflora_review/<id>`. Call
  `flora_review_prepare(id, pdf, pages, image_dir)`. It writes
  `raw/page_manifest.csv` and `raw/review_batches.csv` only once. Create the
  empty persistent image directory before preparing the queue. Do not use a
  disposable session scratch folder; images need to survive new chats.
  A reclaimed cloud container loses this directory and the uncommitted queue
  files below, so "continue <id>" cannot resume there. Finish a cloud review
  in one session (Kiew_2010).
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

Shared code lives in `scripts/` (sourced from the repository root, never
copied into the dataset folder). Do not copy a whole parser from a previous
family: `Lim_2010/raw/build_trait_data.R` is a 2,000-line copy of the
Coode_2018 one.

| Script | Does |
| --- | --- |
| `scripts/flora_fetch.R` | `flora_fetch(family, flora)`: local path of one MyFlora PDF; downloads it once from FRIM if missing, no retry, at most one attempt per 10 min |
| `scripts/flora_source.R` | PDF text-layer check, born-digital page flags, render pages, read transcription, number comparison transcription vs layer; `flora_read_pdf_lines()` caches the layer in `inst/extdata/myflora/text/` by PDF checksum (`flora_pdf_text()`) |
| `assets/myflora_metadata.csv` | one row per MyFlora PDF: family, flora, volume, year, `text_layer` (`born_digital` or `scanned_ocr`) and the page counts behind it; the script that built it is not in the repository, so add a missing PDF's row by hand from `flora_pdf_check()` |
| `assets/flora_references.csv` | one row per entry of the reference lists printed in the local PDFs (only volume chapters have one; family treatments cite inline): `key` (`Surname_Year`), full `citation`, chapter, flora, volume, `pdf_page`; rebuild with `flora_build_references()` in `scripts/flora_references.R` |
| `scripts/flora_review.R` | persistent page manifest, bounded review queue, on-demand rendering and next-chat handoff |
| `scripts/flora_segment.R` | headings, blocks, paragraphs, sections, page lookups; heading patterns are a parameter (`assets/heading_config_examples.R`) |
| `scripts/flora_parse.R` | normalisation, sentence and piece splitting outside parentheses, range and `a x b` parsers, commonness rows, dictionary scoring |
| `scripts/flora_assemble.R` | scorer row collector, copy-down, species to infraspecific inheritance, duplicate merge, final column order, `data.csv`, unmapped summary |
| `scripts/flora_hand.R` | row helpers for tiny families and single papers (`row`, `un`, `tri`, `rng`, `ext`) |
| `scripts/flora_qa.R` | `flora_qa(id)` tables; `flora_dataset_test(id)` |
| `scripts/flora_rerun.R` | `flora_unmapped_find(pattern)` across datasets; `flora_rebuild(ids, workers)` reruns builds in parallel |
| `assets/flora_dictionary.csv` | shared term regex to level rows, loaded by every dictionary-based family parser; `source` names the datasets that added each row; grow it, do not fork it |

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

The scripts are tested by `scripts/test-flora-*.R` and by rebuilding every
dataset built with them ("Changing this skill"). They are read-only with
respect to `data/`, apart from `flora_make_data()`, which writes
`data/<id>/data.csv`.

## Standing rules (user decisions)

- **Editorial guides control source interpretation.** For FPM and TFSS, apply
  the relevant formal guide before any rule below or any pattern inferred from
  a published family treatment. The extraction workflow is secondary evidence:
  revise its assumptions when the guide specifies a different treatment
  structure, scope, description ownership or rank. FPM guidance is *Guide to
  Preparing Manuscripts for The Flora of Peninsular Malaysia* (Kiew et al.,
  2006); TFSS guidance is *Guide to Preparing and Editing Manuscripts*
  (Soepadmo & Wong, 1995). Do not use one guide to interpret the other flora.
  The guides are not in the repository; "Formal flora treatment grammar"
  below is their digest and is the operative version. Do not report the
  missing guides as a blocker. If the user supplies a guide and it disagrees
  with the digest, follow the guide and tell the user so the digest can be
  corrected.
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
  the row noted, since the phrase says X varies (user, 2026-12-05; #243). Do
  not write a local guard for this; pass `negation_re = NULL` only where the
  dictionary scores the negation itself. Watch negation and contrast in any
  clause ("not", "never",
  "rather than", "unlike"): "insect-pollinated rather than self-pollinating"
  scores insect, not self.
- **Regions.** The FPM guide makes a species description Peninsular Malaysian;
  the TFSS guide makes it Sabah--Sarawak, or Bornean when stated as such.
  Retain a source's stated regional scope in `population_region` and `notes`.
  Accept a TFSS `Borneo` record when it cannot be resolved to Sabah or Sarawak,
  but flag its unresolved locality. Do not treat an unspecified Borneo locality
  as Malaysian. Exclude observations explicitly outside the source treatment's
  stated scope, such as India or Thailand, except for cultivated and
  not-native taxa (next rule).
- **Cultivated and not-native taxa are scored** (user, 2026-11-02: useful for
  applied ecology and horticulture). Taxa in a treatment's "Cultivated
  Plants", "Not accepted as native" or similar section are scored like
  native species and are copy-down members. Each mapped row gets a note
  naming the section. A not-native taxon has no local record, so its rows
  get a blank `population_region`. For these taxa only, values stated for
  plants elsewhere ("elsewhere in wild state 150--220 x 7--9 cm", male
  flowers "not seen in Peninsular Malaysia") are scored with a blank
  `population_region` and a note. Sizes of harvested or pruned plants are
  scored with a note saying so (Beentje_2023 question 8).
- **Habit is scored for every taxon the treatment names, described or not**
  (user, 2026-11-04: growth form is in `traits.yml` and must not be lost).
  A taxon with no description of its own still gets the habit the
  treatment states for it: a species or whole genus annotated only in a key
  ("Woody climbers", "Dioecious root-climber"), a taxon named in a family or
  genus remark ("one species, a pantropical shrub (D. viscosa)") or a
  cultivated taxon named in a key. Score `plant_growth_form`, and
  `plant_growth_substrate` and `plant_climbing_mechanism` when stated, with
  the step 4 habit rules (qualified alternatives, stranglers as
  hemiepiphytes, root-climbers as `adventitious_roots`). Put the rows in
  `raw/manual_rows.csv` at the taxon's printed rank, with
  `rank_scored_from` blank (`flora_make_data()` labels it by
  `taxon_rank`), `source_section` naming the key or remark, its page, and a
  note. A genus annotation is not copied down to species the flora
  does not treat. Keep the whole annotation as one unmapped row on the
  same taxon. Excluded, misapplied and out-of-region taxa are not scored.
  In `taxon_flags.csv`, keep the `key annotation` status and count the new
  rows.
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
- **The editor reformats R files on save** (air). Exact-match edits fail after
  a save: re-read the lines and edit by line number, or rewrite the file.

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
  parse a key lead or its dotted indicator line into `trait_data.csv`. The
  one exception is the habit of a taxon omitted from detailed treatment
  (standing rule "Habit is scored for every taxon").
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
  across adjacent organs.
- FPM descriptions describe the species as known in Peninsular Malaysia. TFSS
  descriptions describe it as known in Sabah and Sarawak, or Borneo generally.
  A guide explicitly requires a wider-than-local range to be labelled (for
  example, `outside Borneo`). Retain that qualifier and do not score it as a
  local value without a separately stated local value.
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
- Keys to subspecies, varieties or other infraspecific ranks remain keys and
  are not trait evidence. Their labels establish parentage only.
- A **forma** heading ("forma sarawakensis W.J. de Wilde", in a "Key to
  forms") is a formal infraspecific rank: segment it with its own header
  (`taxon_rank = forma`, name as printed "Knema percoriacea forma
  sarawakensis"; alignment writes "f."), score it like a variety and let it
  inherit from the species. It is not an informal form merged into the
  species with a `form` context (provisional, DeWilde_2000 question 2).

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
    a picture.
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
  for some range dashes ("sepals 4−5", "stipels 0.5−2 mm"). `flora_norm()`
  reads it as a range dash between digits, so a build script needs no local
  replacement (Chai_2002 p. 344; Kochummen_1995, Kochummen_2000,
  Prance_1995, Soepadmo_2000 and Jones_1995 each carried one).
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
  compound ("elliptic-oblong"). Set `rejoin_hyphens = FALSE` to keep every
  hyphen.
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
  `caption_re`, `side_caption_re` and `side_indent`, and inspect dropped lines;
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
  `taxon_flags.csv`. Only their habit is scored, by hand in
  `raw/manual_rows.csv` (standing rule "Habit is scored for every taxon";
  answers Kochummen_2000 question 2). The same holds for whole genera:
  Annonaceae prints full genus descriptions of its eight climbing genera (about
  68 species) only inside the key to genera (habit scored at genus rank), and a
  species outside the region inside a key to species (not scored; Turner_2014
  question 3). Skip the key with a `key` heading so these annotations are never
  segmented as genus blocks. A key-only genus or species can also be missed
  entirely (Adema_1996 Cardiospermum and Dodonaea had no flag): list every name
  after a dot leader in the keys and check each is in `taxon_flags.csv`.
  Annotations in a key to varieties or subspecies under a species description
  are a separate case, treated three ways so far: unmapped (Kochummen_1995,
  Kochummen_2000), scored at variety rank (Jones_1995) and inherited
  (Ashton_2004); Kochummen_2000 question 3 asks for one rule. The rule,
  confirmed by three families (Ng_2002 question 1, Mabberley_2007 question 4,
  Chai_2002 *Isonandra lanceolata* p. 220), follows Jones_1995: couplet lines
  dropped, the description after each variety or subspecies name scored at that
  rank, silent traits inherited from the species. The unlabelled distribution
  and ecology lines of these taxa get a label in `post_blocks` (`dist_start`,
  `eco_start` in the segmenters).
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
`flora_hand()` (Yao_2010 pattern), using the verified text source chosen in
step 2. A one-species family does not require hand transcription when its PDF
text layer is reliable. Larger family: write `raw/build_trait_data.R` using
`flora_parse.R` and the dictionary CSV. The parser itself (organ detection,
clause rules) is bespoke because families differ; keep it short by reusing the
helpers. Do not assign with `<<-` (Jarl flags it): collect a scorer's rows
with `flora_collector()`, walk chunks whose organ carries over in a `for`
loop, and keep other shared state in an environment made with `new.env()`.

**Survey the phrasing before writing rules.** Split the segmented text into
sentences tagged with taxon and section, grep keyword families into a scratch
file, and read that file: substrate and parasitism
(`epiphyt|lithophyt|parasit|host|haustor`), climbing
(`climb|liana|vine|scandent|twin|tendril|hook`), photosynthesis
(`chlorophyll|saprophyt|non-green|leafless`), clonality
(`clump|cluster|colon|stolon|sucker|thicket`), cues
(`rain|dry|flood|mast|gregarious`), phenology
(`deciduous|evergreen|throughout the year|mainly`), scent and pollinators
(`fragrant|scent|odour|pollinat|visit`), and comparisons
(`differs|similar|unlike|resembl`).

Bespoke checklist (decisions that changed per family):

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
- **Unisexual flowers.** Male and female flowers as `entity_measured`;
  staminode lengths are not fertile-stamen lengths (Coode_2018 question 1).
- **Dimension pairs `L x W`.** First dimension is length (state the assumption
  in a metadata question). Score the length trait; if no width trait exists,
  write the width as an unmapped row ("candidate flower_sepal_width").
- **Hedges.** Do not score hedged claims by default. `flora_hedge_re` catches
  common words, not every hedge; inspect wording such as "suggest" and
  "more-or-less" too. Ask before scoring an exception, then record the wording,
  taxon, trait and decision in `metadata.yml` `questions:`.
  A query inside an extreme ("2--4(--?5) cm") hedges only the extreme: score
  the typical range and drop the extreme (provisional, Beentje_2023
  question 11).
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
  commonness alternative: rewrite it as ", rarely dry" first. Count "(" and ")"
  in every Description paragraph first: a missing ")" makes the rest of the
  paragraph one aside, and nothing after it is split or scored. Repair it in
  `source_fixes.csv` (Beentje_2023: P. klossii p. 193, Pandanus genus p. 169).
- **Commonness rows.** Any commonness word splits the trait into rows (`usually`
  for the unqualified value). Several equal-weight values stay in one
  space-delimited cell in text order. Parenthetical extremes `(a--)b--c(--d)` go
  on `extreme_range` rows with the typical range on `usually` rows
  (`flora_hand()`: `ext()`; `tri()` is for a typical mean, `rng()` for a plain
  range). `commonness_qualifier` holds the printed commonness word in lower case
  (`less commonly`, not a near-synonym such as `less often`). The parser's word
  list is `flora_qual_words` in `flora_parse.R`. Add a new printed word there
  rather than recoding it to an existing word. The context has no fixed level
  list. Hand rows may use a printed word the list lacks (Kiew_2010: `most`,
  `a few`, `predominately`). Add such a word to the list only when a parser
  meets it: broad words such as `most` also match "at most".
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
- **Trunk and stem heights** (provisional, Beentje_2023 question 5). A
  height printed for the trunk or stem rather than the plant ("Shrubs.
  Trunk to 2--3 m tall", "Shrubs with stems 30--60 cm tall") is
  `plant_height` with `entity_measured = trunk` or `stem`, as for tree
  ferns.
- **Mapping misfits** (record every one as a metadata question):
  `spirally arranged` -> `leaf_arrangement: spiral`; `rugose` -> `rough`;
  fruit, seed or bud "diameter" -> `fruit_width` /
  `seed_width` / `bud_width` (user, 2026-10-30, globose organs included);
  corolla (or corolla tube) length -> `flower_length` with
  `entity_measured = corolla`, only when the flower itself is not measured
  (user, 2026-10-30; `corolla tube` when only the tube is measured). The
  lobes of a gamopetalous corolla measured apart from its tube ("tube c. 4
  mm long, lobes 4, elliptic, 2--2.5 x 0.8--1.2 mm") -> lobe length as
  `flower_corolla_lobe_length` (in `traits.yml` since 2026-12-02; it
  replaced `flower_petal_length` here, DeKok_2023 question 4), with
  `entity_measured = corolla lobe` (`<sex> flower corolla lobe`). Lobe width
  has no corolla-lobe trait: `flower_petal_width` with the same
  `entity_measured` (provisional, Chai_2002 question 3); `actinomorphic` ->
  `actinomorphic_general`; ovary locules -> carpels (one locule per carpel) only
  when placentation is axile or not stated. A 1-locular ovary with parietal
  placentation has several fused carpels: count stigma lobes, placentas or fruit
  valves when the text gives them, otherwise leave carpels unscored
  (CampbellGasis_1996). Provisional (Cheek_2012 question 4): tepal length of a
  flower with one perianth whorl and no petals -> `flower_sepal_length`; capsule
  valve length ("Fruits: valves 25--29 x 2.2--2 mm") -> `fruit_length`; tepal
  colour -> `flower_colour`. Soepadmo_2000 applies the tepal rule to perianth
  lobes and asks again (question 1). Provisional (Prance_2012 questions 2, 3 and
  7): receptacle tube (hypanthium) length -> `flower_tube_length` with
  `entity_measured = receptacle tube`; mesocarp thickness ->
  `fruit_wall_thickness` with `entity_measured = mesocarp` (endocarp unmapped);
  a printed leaf "(index 1.7--2.7)" -> `leaf_length_to_width_ratio`, unit
  `{dimensionless}`. Provisional (Soepadmo_2000 question 10): "lateral
  veins ..., forming an angle of 40--60 degrees with the midrib" ->
  `leaf_secondary_vein_angle` (unit `deg`); vein number has no trait.
  Provisional (Ashton_2004 questions 1--5): a winged fruit whose wings are the
  persistent calyx lobes (Dipterocarpaceae) is measured on the nut: "Nuts ovoid,
  to 3 x 2 cm" -> `fruit_length` / `fruit_width` with `entity_measured = nut`;
  wing (calyx lobe) sizes stay unmapped as a candidate trait. A named
  connectival appendage ->
  `flower_anther_connective_extension = present_general`. Inflorescence "rachis
  to 8 cm long" -> `inflorescence_length` with
  `entity_measured = inflorescence rachis`; an "axis 2--6 cm long" the same way
  with `entity_measured = inflorescence axis`, but not an axis length "in fruit"
  (Nooteboom_2010 question 4). Leaf (terminal) and flower bud sizes ->
  `bud_length` / `bud_width` with `entity_measured = leaf bud` or `flower bud`.
  Crown shape ("crown hemispherical, dense") -> `plant_canopy_form`. Provisional
  (DeWilde_2018 questions 3--7): fused anthers of a synandrium ("synandrium ...
  with 2--6 completely fused anthers", "anthers 7--11") ->
  `flower_fertile_stamens_count`, one stamen per anther; anther locule counts
  stay unmapped. Perianth lobes of a gamophyllous, one-whorled perianth ("lobes
  3 or 4", "perianth 3-lobed") -> `flower_perianth_merism`. Provisional (Ng_2002
  questions 2--4): calyx lobe or tooth number of a male or female flower ("calyx
  divided into 4 lobes") -> `flower_perianth_merism` with
  `entity_measured = male flower` or `female flower`; a corolla length "in bud"
  is not `flower_length`. Provisional (Mabberley_2007 questions 3 and 7): petal
  or corolla lobe number of a polypetalous or shallowly lobed corolla ("petals
  5", "corolla ... divided into 5 lobes") -> `flower_perianth_merism`, calyx
  lobe number then unmapped; anthers of a staminal tube ("anthers 8--10") ->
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
  "each with 2--4 leaflets" -> `leaflet_count` `{count}`; bipinnate "pinnae 5--9
  pairs" and "Leaflets 6--16 pairs per pinna" -> `leaflet_count` with
  `entity_measured = pinnae` / `leaflets per pinna`. The "Leaflets ..." sentence
  is the leaflet: shape, base, apex and hairs on the leaf traits with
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
  `stipule_present` (alternatives such as "present or absent" not scored);
  sepal whorls described apart ("outer sepals ..., inner sepals ...") ->
  `flower_sepal_length` / `_width` with `entity_measured = outer sepals` or
  `inner sepals`, as the petal whorls of Turner_2014. Provisional
  (Ashton_2011 question 7): twig cross-section ("round in cross-section",
  "4-angled", "narrowly 4-winged") -> `stem_shape` (terete, angular, winged,
  flattened) with `entity_measured = twigs`; the dictionary rows block
  "hardly winged"; "4-ribbed" stays unmapped.
- **Leaf hairs per surface** (user, 2026-11-02; Soepadmo_2000 question 6,
  Kochummen_1995, Prance_1995). "glabrous above, tomentose below" ->
  `leaf_hairs_adult_leaves = hairy`; glabrous only when both surfaces are;
  not scored when a surface is glabrescent. Hairs confined to stomatal
  crypts or cavities ("stomatal crypts filled with grey lanate pubescence
  beneath", Parinari) do not make a surface hairy: leave that surface
  unscored and the clause unmapped.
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
  clause reaches the database as the row's measurement remark (step 10), so
  "rarely subopposite" stays apart from "usually opposite" (#273); add no
  note. `flora_score_cat()` does this itself: a term no dictionary row
  matches is scored again with its "sub" prefix masked (`flora_sub_re`). Add
  a row only for an own sub- or semi- level, above the base row. Words where
  "sub" does not mean "nearly" (subulate, suberose, subtending, subcanopy)
  are skipped by `flora_sub_re`; add a new one there. "Nearly entire" and
  "nearly globose" are not "sub" terms and stay unscored.
- **Colour markings and tinges are not the colour** (user, 2026-10-30). Score
  only the ground colour. Stripes, spots, blotches, veins, "-tinged",
  "suffused", "flushed" and part-of-organ colours ("basally reddish", "red
  at the tip") stay in `trait_value_raw` and an unmapped row.
  Colours of dried specimens ("drying black", "grey-brown when dry") are
  herbarium colours, not the living colour: never score them for any
  organ. Other dried states are not traits either: "dry pericarp 2--3 mm
  thick" (TFSS) gives the thickness, not `fruit_fleshiness = dry`; the
  dictionary blocks "dry pericarp", "when dry" and "drying" for that trait
  (DeWilde_2000, 115 false rows before the fix). The fruit colour is the
  ripe colour: "green ripening red" ->
  red (provisional, Turner_2014 question 2; DeWilde_2018 and
  Kochummen_1995 already drop the dried part).
- **Australian precedent.** For a family that also grows in Australia, check
  how the AusTraits flora datasets score it (`ABRS_2023`, `NHNSW_2023`,
  `NTH_2023`, `RBGV_2023` in traitecoevo/austraits.build) before asking a
  mapping question.
- **Ambiguous sentences.** "glossy above, sparsely minutely pubescent,
  subglabrous beneath": score one reading, flag it.
- **Ecology, Distribution, Notes, Phenology** paragraphs require a reviewed
  pass. Use `raw/manual_rows.csv` when manual rows help; it has the same columns
  as `trait_data.csv`. Each row needs the source clause and page; set
  `population_region` when stated and `source_id` when citing another work.
  Exclude observations outside the treatment's scope and values borrowed from
  another FPM or TFSS treatment. In Lim_2010, the Borneo measurements cited from
  Yii_1995 (TFSS) are not scored; the source text remains in the transcription.
  For TFSS observations stated only as Borneo, apply the unresolved-locality
  rule above. Any paragraph (species, genus or family Reproductive biology,
  Ecology) that reports an observation on a named species, or cites another work
  for it, is scored on that species' own rows, not copied down, with the cited
  work as `source_id` and a blank `population_region` unless a place is stated
  (user, 2026-11-02, after Cheek_2012 question 9 and Prance_2012). A cited
  observation printed in both the FPM and the TFSS treatment is scored in both
  datasets, each with the cited `source_id`. When the cited work is the
  counterpart treatment itself, the passage is borrowed (standing rule
  "Regional counterparts") even if it names other species: DeKok_2023's
  Reproductive biology cites "Ng, 2002: 32" and restates Ng's D. ismailii
  and D. kaki as D. insidiosa and D. discolor; it stays unmapped
  (provisional, DeKok_2023 question 7).
- **Collection months** (provisional, DeKok_2023 question 2). Recent FPM
  species Ecology ends "Collected in flower from March to July and fruit
  from July to April" (also "in May", "between December and August"). Score
  the months as printed in `flowering_time` and `fruiting_time`, a range
  across the year end wrapping round, with a note that they are months of
  collections (Kiew_2015 did the same). "Fruiting all year round" is every
  month (standing rule "Tropical, aseasonal").
- **Climbers** (provisional, Cheek_2012 question 2). "Climber to 15 m tall"
  goes to `plant_height_climbing_plant`, not `plant_height`. Stem diameter
  of climbing stems is not `stem_diameter` (measured at the plant base):
  keep it unmapped. Tendrils that support the stems are
  `plant_climbing_mechanism = tendrils`; "climbing by adventitious roots"
  (Freycinetia) is `adventitious_roots` (user, 2026-10-30). "Vine" ->
  `climber_herbaceous` unless stated woody; "liana" or "woody climber" ->
  `climber_woody`; drop the generic `climber` when a specific one is
  scored. A qualified climbing habit is a growth-form alternative: "shrub,
  rarely climbing" -> shrub `usually` + climber `rarely` ("climbing",
  "scandent" and "twining" count; "scrambling" alone does not).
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
- **Clumping is not clonality** (user, 2026-10-30). "Clustering",
  "clump-forming", "forming thickets" stay unmapped unless the text names a
  spreading organ (stolons, suckers, a spreading rhizome); then score
  `vegetative_reproduction_ability` and `clonal_spread_mechanism`.
- **Unarmed twigs** (provisional, DeKok_2023 question 3). "Twigs ...,
  without spines" -> `plant_physical_defence_structures = absent` with
  `entity_measured = twigs`; "unarmed" plants -> `absent` as in Hou_2000. A
  qualified higher-rank statement ("Twigs rarely with spines") is not
  scored.
- **Rosette** scores both `stem_growth_habit = rosette` and
  `leaf_arrangement = rosette` wherever either is described (user,
  2026-10-30).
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
- **Cues** (user, 2026-10-30). Fire is out of scope, other cues are not.
  Stated triggers of flowering or germination (rain, a dry spell, floods,
  temperature, gregarious or mast flowering) go to `flowering_cues` /
  `germination_cues` where a level fits, with the clause in
  `trait_value_raw`. Hedged cues and cues with no level stay unmapped.
  Nursery treatments (scarification, soaking) are not cues.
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
- **Cultivated plants of native taxa** (Kiew_2015, pending its question 19;
  whole cultivated and not-native taxa follow the standing rule). Score an
  observation on cultivated plants only when it is within the treatment's
  region, and say "cultivated" in `notes` and the
  trait's `methods` (Kiew_2015 Trigona bees on cultivated *Nymphaea
  nouchali*). Keep cultivation outside the region, in aquaria or at an
  unstated place unmapped (for example "In cultivation, it flowers in July").
  Do not score uses or the origin of cultivated populations.
- **Pollinators** (Kiew_2015, pending its questions 17 and 18). Insects seen on
  flowers are `flower_visitor`. A pollinator stated without a hedge goes to
  `pollination_vector_known` or `pollination_syndrome`, as the text supports
  (user, 2026-10-30). A hedged pollinator ("suggesting bee pollination",
  "possibly beetle-pollinated") is a hedge: unmapped by default.
  `pollination_vector_possible` is the trait for an approved exception; record
  the wording in `questions:`. Self-pollination and cleistogamy go to
  `breeding_system` (`autogamy`, `cleistogamy`).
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
  NorEzzawanis_2010 also applies questions 2 and 3.
- **Lycophytes** (Selaginellaceae, Wong_2010; provisional, Wong_2010
  questions 2, 3 and 8). Score every leaf kind (lateral, median, axillary,
  main-stem and basal stem leaves) into the leaf traits and name it in
  `entity_measured`. Lateral and median leaves in four rows (heterophylly)
  are `leaf_heterophylly = anisophyllous`. "Suberect" ("arched ascending")
  is `stem_growth_habit = decumbent`. Rhizophores, strobilus symmetry,
  sporophylls, arista length and spores have no trait: keep them unmapped.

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
  the parser. A commonness word earlier in the piece also qualifies the
  unqualified chunks after it ("Bark generally greyish, smooth": smooth is not
  universal); set the row's `piece_qualified` column to TRUE and
  `flora_copy_down()` bars it. A qualified row that adds no level is not an
  alternative: Syzygium "leaves opposite, rarely subopposite or partially in
  3s" scores `opposite` twice, so its `usually` row is copied (#273; the
  unscored "in 3s" does not stop it, to be confirmed in #272). Chunks before
  the word stay unqualified: "Leaves
  simple, entire, alternate, usually distichous" copies simple, entire and
  alternate (provisional, DeWilde_2018 question 11). Most specific rank wins
  (group, genus, family), counting every row that states the trait: when that
  rank's row is rejected, nothing is copied (genus Castanopsis "spirally
  arranged or distichous" stops the family "spirally arranged", Soepadmo_2000).
  `entity_measured` is part of the trait: male and female (or other entity)
  values are tested and copied separately, so give higher-rank rows the same
  `entity_measured` labels as the species rows. `attr(, "rejected")` lists
  agreement-test failures (`reason = "agreement"`) and statements naming an
  alternative (`"alternative"`); inspect it and preserve other ineligible
  clauses separately in the bespoke parser.
- Do not copy a value for an organ to a species whose description says the
  organ is unknown or not seen in the region ("Male inflorescence unknown"):
  filter the copied rows by `entity_measured` (Beentje_2023 question 12).
  "Fruits and Seeds unknown" blocks fruit and seed copy-down the same way
  (Kiew_2010: family "1-seeded achenes" kept at family rank only).
- One printed term mapped to two levels ("tree ferns" -> `fern palmoid`,
  "tree palmoid") fails the single-level filter of `flora_copy_down()`.
  When the statement names no alternative, set `single_term = TRUE` on that
  higher-rank row: it is then copied when every member that scores the trait
  includes all its levels (provisional, Jaman_2020 question 7).
- Use `flora_inherit_infraspecific()` for `subsp.`/`var.` silent on a trait.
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

`source_id` is filled for every row that cites another work (never inferred by
regex from `notes`).

### 8. Vouchers (B, hand transcription)

`raw/<Author_Year>_vouchers.csv`: types, types of synonyms and figure
specimens, transcribed by hand; citations are too irregular for regex
(`holotype?`, `n.v.`, barcode ranges, mixed sheets, `s.n.`). This is a separate
pass and can be done by a cheaper model. Columns:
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
  `trait_scoring_method`, plus `form` when forms are merged. Declare every
  context actually used in `data.csv`.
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
2. `flora_dataset_test("<id>")`: quiet wrapper for
   `traits.build::dataset_test()`.
3. `traits.build::dataset_process()` (see `build.R` for the call): inspect
   `excluded_data`. Schema tests pass even when allowed-value mismatches exist.
   It also catches build failures after the schema checks. Yao_2010 was never
   processed.
4. Align taxon names (after `dataset_process()` passes; names stay as
   printed in `data.csv`). Follow "Add a new dataset's names" in
   `inst/notes/taxonomy/README.md`, passing the `dataset_process()` output as
   `database`: `build_align_taxon_names()` writes `taxonomic_updates` in
   `metadata.yml`; review every fuzzy and unmatched name, and fix or delete a
   wrong entry by hand (a fuzzy match that changes the genus is often wrong).
   Rerun `dataset_process()`, then `build_update_taxon_list()` adds the new
   aligned names to `config/taxon_list.csv`. Report unmatched names and the
   fuzzy matches kept.
   This step is best-effort. It needs the WCVP reference, and building it
   needs network access to `sftp.kew.org` and `api.gbif.org` (see
   "Environment" in the taxonomy README). If the reference cannot be built
   (network or permissions), do not wait: leave `taxonomic_updates` and
   `config/taxon_list.csv` alone and open the PR. State in its report that
   alignment was skipped and why (the error, or the refused host or
   command). The dataset lands with no `family` for its taxa; `check-pr.yml`
   lists them, and `align-taxonomy.yml` aligns them after merge.
5. Check completeness independently of schema tests: compare all accepted
   species and infraspecific headings, description and later sections, unmapped
   clauses, and type/figure vouchers against the source. Passing QA does not
   establish completeness.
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
| Hedged statements scored in Yao, skipped in Coode | decide once per family, ask |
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
figure captions). Keys are not trait evidence here either. Skip pure
comparisons ("much hairier than H. basaltica"); they cannot be scored for
either taxon. When the paper's diagnosis disagrees with its description, keep
the description and put the disagreement in `notes`. Values that apply through
a genus or group statement use that `rank_scored_from`; never copy hedged
statements. Extent of occurrence, linear range and population size are not
traits; mention them in the report.

## Parallel processing

Only after the shared scripts and dictionary are stable. One family per agent,
one branch per family; issue per family with family, flora (FPM or TFSS),
dataset id and these
standing rules. Completion requires the source reconciliation in step 11, not
just `dataset_test()` passing; attach QA tables and a summary of unmapped terms
and questions. Start with small families to grow the dictionary, merge
dictionary additions centrally, and keep `config/traits.yml` changes out of
family branches. Family branches may change this skill (next section), so
merge each family PR before starting a branch that depends on its changes.

## Changing this skill

This skill is evolving family by family toward a general, stable workflow for
all FPM and TFSS treatments. An agent processing a family may edit `SKILL.md`,
`scripts/` and `assets/` here when the family exposes a gap or an error.

- Each change should make the next family easier, not just this one. Put
  family-specific handling in that family's `raw/` files (build script,
  heading configuration, `source_fixes.csv`).
- Prefer generalising or merging an existing rule over adding a new one. Remove
  or rewrite a rule that a new family contradicts, and say so in the commit.
- Do not change a standing rule (user decision). Propose the change in the PR.
  Mark a new rule `provisional (<ID> question N)`, with a matching question in
  that dataset's `metadata.yml`, until a second family confirms it; then drop
  the marker in a `confirmed` change.
- Never edit `config/traits.yml` from a family branch.
- Commit each logical change separately from data commits, with the prefix
  `skill:`. The commit body states the problem, the evidence (taxon and page)
  and the change. Dictionary additions get their own commit.
- After changing `scripts/` or `assets/`, run `scripts/test-flora-*.R`, then
  rerun `raw/build_trait_data.R` and `flora_make_data(id)` for every other
  `data/<id>/` built with these scripts (`flora_rebuild()`, "Rerunning
  processed datasets for a new trait"). It runs `workers` builds at once
  (default: cores minus one; lower it if memory runs short). A change to
  `SKILL.md` alone needs no rebuild. For a dictionary-only change, first
  rebuild the datasets where `flora_unmapped_find()` matches the new terms,
  as a quick check; the full rebuild is still required before the PR.
  `git diff --stat data/` must show no changes outside the current family;
  explain any intended change in the commit, otherwise revert. A new or
  widened dictionary term also matches family and genus text, and
  copy-down then spreads it to every member: read each added row with
  `rank_scored_from` set before accepting the diff (the AusTraits sister
  skill copied a habitat word to 505 Grevillea species this way). Report
  datasets that could not be rebuilt (for example a missing local PDF).
- In PR and issue bodies, give the plain term first, then the code name in
  backticks on first use, and link the glossary once (README "Plain terms in
  writing"). Use the glossary's pairings; add a missing term there.
- List every change in the PR under "Skill changes made" (file, change, kind:
  `new`, `generalised`, `confirmed` or `removed`, reason, evidence, regression
  result) and unfixed problems under "Skill issues not fixed".

## Open questions for the user

This is the register of undecided skill questions; the GitHub issues that
raised them are closed. When a family meets one of these cases, apply the
current treatment, record a metadata question, and raise the decision in
the PR. When the user decides, change the rule and delete the item here.
Rules marked `provisional (<ID> question N)` are tracked by that marker
(`grep -n provisional SKILL.md`), not listed here.

- **Hedged statements.** Confirm whether accepted Yao_2010 hedges should
  remain scored; default for new families is not scored. Another option:
  score them with the hedge word as a `scoring_certainty` context, as the
  AusTraits sister skill does ("probably bird-pollinated").
- **Kiew_2015 questions 4, 17, 18 and 19** settle the aquatic,
  cultivated-plant and pollinator rules in step 4.
- **Values per subspecies inside a species clause** ("10--15 x 6--10 cm
  (subsp. agamii) or ... (subsp. diminuta)", Shorea agamii p. 220,
  Ashton_2004). Now unmapped. Options: route each value to the named
  subspecies as its own rows (blocking inheritance of that trait), or keep
  unmapped (#171).
- **One piece giving two sizes for two forms** (Shorea ovalis p. 302,
  Ashton_2004). Now the first size is scored. Options: first size, both
  as separate observations with a `form` context, or unmapped (#171).
- **Indumentum sentences listing several organs** ("Twig, inflorescence,
  petiole and leaf bud persistently pubescent", about 700 Ashton_2004 rows,
  question 10; "Twigs, buds and stipules with dense rusty stellate hairs",
  Pterospermum p. 368, Wilkie_2011). Now unmapped. Options: split into
  `stem_hairs` and `leaf_hairs_adult_leaves` when the organ is listed and the
  hairs are persistent, or keep unmapped (#171). The AusTraits sister
  skill copies such a sentence into each listed organ's sentence and
  reads only hairs from it (Chinnock_2007_2). A sentence for the whole
  plant, "Parts glabrous." (96 Ashton_2011 species), is scored as
  `stem_hairs` and `leaf_hairs_adult_leaves` = glabrous; "Young parts
  glabrous" and "Exposed living parts ... hairy" stay unmapped
  (provisional, Ashton_2011 question 3).
- **Caudate, cuspidate and tapering** have no level: `leaf_apex_shape`
  lacks caudate and cuspidate, and a "tapering" base may be cuneate or
  attenuate (Sterculia cuspidata, S. stipulata, Wilkie_2011). Now
  unmapped. Options: map caudate to `acuminate` and cuspidate to
  `apiculate`, or ask upstream for the levels.
- **Scabrid, lepidote, epilose** have no hair level (Ashton_2004
  "cream-lepidote below": peltate scales). Now unmapped or blocked.
  Decide whether, and to which levels, they map (#171).
- **"Fruits eaten by" an animal.** DeWilde_2018 family Ecology (p. 128,
  primates, elephants, squirrels) is not scored; Nooteboom_2010 question 5
  scored "eaten by birds" as `dispersers = birds`. Options: eating is not
  dispersal unless the text says the animal disperses the seed, or a named
  eater is a disperser (#177; user, 2026-11-06: decide later). The
  AusTraits sister skill scores "fruit eaten by X" as `dispersers` X plus
  `endozoochory`, and "seeds eaten by X" alone as a seed predator.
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
