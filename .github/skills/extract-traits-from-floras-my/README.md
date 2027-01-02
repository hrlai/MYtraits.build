# Flora extraction: a guide for people

This folder holds the `extract-traits-from-floras-my` skill. It turns one
family treatment of the Flora of Peninsular Malaysia (FPM) or the Tree Flora
of Sabah and Sarawak (TFSS) into one dataset, `data/<Author_Year>/`.

[`SKILL.md`](SKILL.md) is written for agents. It and
[`references/scoring_rules.md`](references/scoring_rules.md), the scoring
rules written to be read alone by curators and botanists, hold every rule.
This README lists the commands, in order, and links each step to the part of
`SKILL.md` that explains its decisions. It does not repeat the rules.

This guide assumes you work in an IDE such as RStudio, Positron or VS Code.
You copy a family's scripts from the closest example, edit them there and
run them from the editor. Working from a terminal also works:
`uvr run <file.R>` runs any script below in the project library.

AusTraits has a sister skill for Australian floras,
[`extract-traits-from-floras`](https://github.com/traitecoevo/austraits.build/tree/develop/.claude/skills/extract-traits-from-floras)
in `austraits.build`. The two have drifted apart for good reasons: its
sources are mostly web fact sheets and Australian flora treatments, ours are
long family treatments of a tropical flora. It is a sister, not upstream: do
not copy its rules here without checking them against `SKILL.md`. Where the
two differ, see [AusTraits and MYtraits
conventions](#austraits-and-mytraits-conventions).

## Setup

- uvr is the package manager: it installs the packages pinned in `uvr.lock` into
  the project library, for the R version in `.r-version`. Run `uvr sync` once in
  a terminal, and again whenever `uvr.lock` changes. See "Environment" in
  [`.github/copilot-instructions.md`](../../copilot-instructions.md).

- Open the repository root as the IDE's project, so that R starts there and
  runs `.Rprofile`. It links the uvr library, loads `traits.build` and sets
  a UTF-8 locale. If it warns that it could not, set `LANG=C.UTF-8` first:
  under the C locale R reads only part of `config/traits.yml` and gives no
  error.

- PDFs go in `inst/extdata/myflora/pdf/FPM/<Family>.pdf` and
  `inst/extdata/myflora/pdf/TFSS/<Family>.pdf`. `flora_fetch()` puts them
  there. Text layers are cached in `inst/extdata/myflora/text/`. Both
  folders are git-ignored.

- **Never commit PDFs or page images.** Pre-commit refuses them.

- Work on a branch named as the dataset ID (or as the issue says, when small
  families share a PR), from `origin/main`:

  ```bash
  git fetch origin
  ```

  ```bash
  git switch -c <ID> origin/main
  ```

All R below runs from the repository root. The scripts are in
`.github/skills/extract-traits-from-floras-my/scripts/`; `S` stands for that
path:

```r
S <- ".github/skills/extract-traits-from-floras-my/scripts"
```

## One family, in order

### 1. Fetch the PDF

```r
source(file.path(S, "flora_fetch.R"))
pdf <- flora_fetch("Ebenaceae", "FPM") # or "TFSS"
```

It downloads only when the file is missing, and tries at most once per 10
minutes. If it fails, stop and try later. It warns if the file's MD5
checksum differs from the `md5` column of the metadata table: then your PDF
is not the one the existing datasets were built from, so ask before going
on. A blank `md5` is only reported; fill it with
`tools::md5sum(pdf)` when you build a dataset from that PDF. Look up the
PDF's `text_layer`
(`born_digital` or `scanned_ocr`) in
[`assets/myflora_metadata.csv`](assets/myflora_metadata.csv). Decisions:
[step 1](SKILL.md#1-choose-the-source-and-check-the-text-layer-g).

### 2. Check the text layer

```r
source(file.path(S, "flora_source.R"))
flora_layer_flags(pdf, pages = 8:117) # the treatment's PDF pages
```

It returns only the pages to look at, with the reason. An empty result means
no page needs an image check.

- Born-digital: read the layer as it is. Look at page images only for
  flagged pages.

- Scanned: every page is checked against its image. Use the review queue
  (`flora_review_prepare()`, `flora_review_next()`; see
  [Resumable scanned-source review](SKILL.md#resumable-scanned-source-review)).
  The checked text goes in `raw/<Family>_transcription.txt`. Then:

  ```r
  flora_compare_numbers("data/<ID>/raw/<Family>_transcription.txt", pdf)
  ```

Repairs to the text go in `raw/source_fixes.csv`
(`pattern, replacement, page, reason`). Decisions:
[step 2](SKILL.md#2-decide-the-text-source-b-user-rule).

### 3. Segment

Write `data/<ID>/raw/segment_source.R`: copy the one from the closest
example (below) and change the page range, running heads and heading
patterns. It reads the text with `flora_read_pdf_lines()` (born-digital) or
`flora_read_transcription()` (scanned), then splits it into taxa and
sections with `flora_segment()`. Heading patterns for two families are in
[`assets/heading_config_examples.R`](assets/heading_config_examples.R).

```r
source("data/<ID>/raw/segment_source.R")
```

Check the paragraph table: each taxon has the right rank and parent, and
captions and running heads are gone. Decisions:
[step 3](SKILL.md#3-segment-the-treatment-g-engine-b-headings) and, for TFSS,
[TFSS segmentation](SKILL.md#tfss-segmentation).

### 4. Build `raw/trait_data.csv`

Write `data/<ID>/raw/build_trait_data.R`, again from the closest example. It
sources `segment_source.R` and the shared scripts, scores each description
with the shared parser (`flora_describe_paras()`) and the family's own rows, and
ends with `flora_write_dataset()`, which copies family and genus values down and
writes `raw/trait_data.csv`, `raw/unmapped_terms.csv`, `raw/taxon_flags.csv` and
`data.csv`. A family of one to three
taxa needs no segmenter: write the rows with `flora_hand()`
(`scripts/flora_hand.R`; `data/Yao_2010`).

```r
source("data/<ID>/raw/build_trait_data.R")
```

Values from Ecology, Notes and other later sections go in
`raw/manual_rows.csv`. Type and figure specimens go in
`raw/<ID>_vouchers.csv`, by hand. Decisions: steps
[4](SKILL.md#4-parse-descriptions-b-with-g-helpers) (its
[scoring rules](references/scoring_rules.md)),
[5](SKILL.md#5-higher-rank-values-g-with-user-rules),
[6](SKILL.md#6-unmapped-records-g-format-b-content),
[7](SKILL.md#7-assemble-rawtrait_datacsv-g) and
[8](SKILL.md#8-vouchers-b-hand-transcription), and the
[standing rules](SKILL.md#standing-rules-user-decisions).

### 5. Write `data.csv`

```r
source(file.path(S, "flora_assemble.R"))
flora_make_data("<ID>")
```

`flora_write_dataset()` already does this.

It writes `data/<ID>/data.csv`. Unmapped rows stay in `raw/trait_data.csv`.
Decisions: [step 9](SKILL.md#9-datacsv-g).

### 6. Write `metadata.yml`

Copy the closest example's `metadata.yml` and edit it by hand. Keep no
generator script. Then register the dataset: this regenerates `build.R` and
`remake.yml` with `traits.build::build_setup_pipeline()`.

```r
source(".github/scripts/setup_pipeline.R")
```

Decisions: [step 10](SKILL.md#10-metadatayml-b).

### 7. QA

```r
source(file.path(S, "flora_qa.R"))
qa <- flora_qa("<ID>")
```

It reads `raw/trait_data.csv` (and `data.csv` and `metadata.yml`, once they
exist), writes nothing, and prints one table per check:

- traits not in `config/traits.yml`;
- duplicate keys, which fail the test in step 8, and different values for
  the same key;
- numeric ranges per trait and unit: min above max, mixed units, and values
  outside the trait's allowed range after unit conversion;
- every categorical term next to the level it was mapped to, levels the
  build would exclude, and the same value scored at two ranks;
- flowering and fruiting calendars that are not 12 months long;
- leftovers: number ranges with a hyphen or en dash, numbers with no unit;
- measurement misses: a clause with an organ and a number but no numeric row;
- the unmapped share, and the rows copied down from each rank;
- coverage of the core traits per taxon;
- contexts, traits and sources used in `data.csv` but missing from
  `metadata.yml`.

Read every table. Most catch format slips; the term table is where misread
terms show. Decisions: [step 11](SKILL.md#11-qa-and-build-checks-g).

### 8. Test the dataset

```r
flora_dataset_test("<ID>") # from flora_qa.R
```

It runs `traits.build::dataset_test()`, the same test every dataset must
pass. That checks that `data.csv` and `metadata.yml` read without error and
hold only allowed characters, and that `metadata.yml` matches the schema:
sources, contributors, dataset fields, contexts and locations. It also checks
that every trait, in `traits:` and `substitutions:`, is in
`config/traits.yml`, and that substitutions are well formed. It does not check
that values are allowed levels: step 9 does. The wrapper prints only the
number of failed tests and their messages, without the long progress log.

### 9. Process the dataset

From here on the dataset is handled by `traits.build`, like any other
dataset; nothing below is flora-specific. `build.R` is generated by
`traits.build` (step 6), and these are its calls for one dataset. The full
build then updates taxonomy with `dataset_update_taxonomy()` and joins the
datasets with `traits.use::bind_databases()`.

```r
schema <- get_schema()
resource_metadata <- get_schema("config/metadata.yml", "metadata")
definitions <- get_schema("config/traits.yml", "traits")
unit_conversions <- get_unit_conversions("config/unit_conversions.csv")

config <- dataset_configure("data/<ID>/metadata.yml", definitions)
processed <- dataset_process(
  "data/<ID>/data.csv", config, schema, resource_metadata, unit_conversions
)
processed$excluded_data
```

Rows in `excluded_data` passed the tests but will not reach the database.
Fix them or record them as questions.

### 10. Align taxon names

Follow "Add a new dataset's names" in
[`inst/notes/taxonomy/README.md`](../../../inst/notes/taxonomy/README.md),
passing `processed` from step 9. It needs network access to build the
reference; without it, skip this step and say so in the PR (step 11.4 of
`SKILL.md`).

### 11. Open the PR

Stage files by path (`data/<ID>/`, `build.R`, `remake.yml`). The PR body
follows "Report when done" in
[`.github/prompts/extract-flora.md`](../../prompts/extract-flora.md).

## Other tasks

**Rerun existing datasets** after a change to the shared scripts or
dictionary. Each rebuild resegments from the PDF, so the PDFs must be local:

```r
source(file.path(S, "flora_rerun.R"))
flora_rebuild(c("DeKok_2023", "Ng_2002")) # default: every flora dataset
```

Then check `git diff --stat data/`. See
[Changing this skill](SKILL.md#changing-this-skill).

From the shell, the same rebuild prints `git diff --stat` for each dataset, with
the number of copied-down rows added and removed per trait since the last
commit, and exits non-zero if a build fails (no IDs: every flora dataset):

```sh
uvr run .github/skills/extract-traits-from-floras-my/scripts/flora_rerun.R -- DeKok_2023 Ng_2002
```

**QA and test from the shell.** Steps 7 and 8 in one command, without an R
session or the PDF. It exits non-zero if a test fails:

```sh
uvr run .github/skills/extract-traits-from-floras-my/scripts/flora_qa.R -- <ID>
```

**Search unmapped text** across every flora dataset, without the PDFs:

```r
flora_unmapped_find("stomatal crypt")
```

It returns taxon, page and verbatim clause. Use it to size the evidence for a
new trait. See
[Rerunning processed datasets for a new trait](SKILL.md#rerunning-processed-datasets-for-a-new-trait).

## Which example to copy

| Family is | Copy | Why |
| --- | --- | --- |
| Tiny (1 to 3 taxa) | `data/Yao_2010` | rows by hand with `flora_hand()` |
| A scanned FPM PDF | `data/Nooteboom_2010` | OCR draft checked against every page image |
| A born-digital FPM PDF | `data/DeKok_2023` | segmented from the text layer |
| A large TFSS treatment | `data/Ashton_2004` | 267 species in one run |
| Ferns | `data/Jaman_2020` | fern organs as leaf and leaflet traits |
| Compound leaves | `data/Hou_2000` | leaf, leaflet and pinna sentences |

`SKILL.md` lists a few more, one per pattern.

Copy the segmenter, not the parser. Families of flowering plants and gymnosperms
with more than about 3 taxa now start with the shared parser,
`flora_describe_paras()`, and add only what is their own
([step 4](SKILL.md#4-parse-descriptions-b-with-g-helpers)); copy
`data/DeWilde_2018_2`. Scripts from before wave 9 each have a parser of their
own, or are typed clause by clause (`data/Phoon_2012`).

## What an LLM does, and how to audit it

An agent (an LLM) does three things a script cannot check alone. Each leaves
a trace a person can audit.

| LLM step | How to audit it |
| --- | --- |
| Transcribing scanned pages | `raw/<Family>_transcription.txt` is committed. An `@page <pdf> <printed>` marker starts each page, so any line can be checked against that page image. `flora_compare_numbers()` lists every number that differs from the PDF's OCR layer. |
| Writing the family's segmenter and its additions to the shared parser (`raw/segment_source.R`, `raw/build_trait_data.R`) | Every row of `raw/trait_data.csv` carries the verbatim clause (`trait_value_raw`) and its page (`pdf_page`, `printed_page`). Sample rows and read the clause. Unscored clauses stay in the file as unmapped rows. |
| Hand rows (`raw/manual_rows.csv`, `flora_hand()` rows, vouchers) | Same columns: verbatim clause and page on every row. |

`flora_qa()` and `flora_dataset_test()` catch format errors, not misreads.
Judgement calls are numbered questions in `metadata.yml`, collected for
botanists in
[`inst/notes/flora_questions/`](../../../inst/notes/flora_questions/).

## AusTraits and MYtraits conventions

Where the sister skill (linked at the top) and this one differ. Neither
column is the reference for the other.

| Topic | AusTraits sister skill | MYtraits (rule in `SKILL.md` or `references/scoring_rules.md`) |
| --- | --- | --- |
| Names | Not in the skill; AusTraits aligns to the APC with APCalign | Kept as printed; aligned afterwards with taxonAlign (step 11) |
| Seasons | Season words become months (tropical wet season: Nov to Apr) | Aseasonal tropics: months only as printed (standing rules) |
| Habit | Shrubs, herbs, geophytes, mallee | Mostly trees; also climbers, ferns, aquatics ([scoring rules](references/scoring_rules.md#habit-and-life-form)) |
| Fire | Many fire traits | None; other cues kept (standing rules) |
| Ecology text | Habitat read for substrate and water plants; kept as `habitat_description` | Altitude and habitat have no trait: unmapped (step 6) |
| Regions | Every region's values kept, on `population_region` rows | Treated species only; values for plants elsewhere get a blank `population_region` and a note (standing rules, "Regions") |
| Typical values | Some scored as `inferred` when the text is silent | Never: only what the text states (standing rules) |
| Candidate traits | Scored in `data.csv` under descriptive names not yet in `traits.yml` | No placeholder traits here: unmapped rows, proposed to the AusTraits Plant Dictionary maintainers as upstream trait requests (standing rules; [upstream trait requests](SKILL.md#upstream-trait-requests)) |
| Infrageneric groups, excluded species | No rules | Common; group copy-down, excluded species flagged (steps 3 to 5) |
| Data shape | `raw/build_data_csv.R` writes `data.csv`, wide (some datasets now long) | Long `data.csv` from `flora_make_data()` (step 9) |
| Derived values | Some traits worked out from others (`plant_height_type`; woodiness and life history from growth form) | Never: only what the text states (standing rules; #268) |
| Compound colours | Head colour only, also in `flower_colour_detailed` | Every colour word; `flower_colour_detailed` from the `flower_colour` terms (step 4; #270) |
| Copy-down | Majority veto; hedged group statements copied with their hedge word | Every member that scores the trait must agree; hedges never copied (step 5) |

### Comparing again

The sister skill keeps changing. Its useful general items were checked in
[#268](https://github.com/hrlai/MYtraits.build/issues/268). Last compared:
`traitecoevo/austraits.build@d908635` (2026-11-26).

After each wave of datasets, list the sister files changed since then:

```bash
gh api repos/traitecoevo/austraits.build/compare/d908635...develop --jq '.files[] | select(.filename | startswith(".claude/skills/extract-traits-from-floras/")) | .filename'
```

If any changed, read the diff (`.patch` in the same output) and check each
new item against `SKILL.md` and its standing rules, as in #268. Then update
the commit above.

## Glossary

Terms used in `SKILL.md`, PR and issue bodies. Each entry gives the plain
meaning, then the name used in code. Where
[`questions.md`](../../../inst/notes/flora_questions/questions.md) defines a
term, the wording here is the same.

- **Trait**: a standard character in the database, such as fruit length.
  Defined in `config/traits.yml`.
- **Level**: one allowed value of a trait with set categories, such as
  `toothed_serrate` for leaf margin.
- **Row**: one value of one trait for one taxon.
- **Score** or **record**: enter a value for a trait. **Map**: match a
  flora's term to the nearest trait or level.
- **Parse**: split a description into sentences, pieces (at ";") and chunks
  (at ","), and read terms and numbers from them (`flora_parse.R`).
- **Mapped** and **unmapped**: a mapped row has a trait. An unmapped row
  keeps a clause that has no trait yet, with a blank `trait` and a note
  `UNMAPPED: <organ> | <character> | <detail>`. Both are in
  `raw/trait_data.csv`; only mapped rows reach `data.csv`.
- **Entity measured**: the part a value was taken from, such as leaf bud or
  male flower bud (`entity_measured`).
- **Qualifier**: a word that limits a statement, such as "usually",
  "mostly", "sometimes" or "except in ...". An *unqualified* statement has
  none (`commonness_qualifier`).
- **Hedge**: wording that makes a claim uncertain, such as "possibly" or
  "suggests". New floras score hedged claims with the word in
  `scoring_certainty`; the parsers skip them (`flora_hedge_re`).
- **Copy down**: apply a statement made for a family or genus to each
  species in it. `rank_scored_from` names the rank the value came from:
  `family`, `genus`, `species_group`, or `species` for a subspecies or
  variety that inherits from its species. Blank means the taxon's own
  description.
- **Born-digital** and **scanned**: a born-digital PDF holds the
  publisher's own text. A scanned PDF holds page images with OCR text added
  later. `text_layer` is `born_digital` or `scanned_ocr` in
  `assets/myflora_metadata.csv`.
- **OCR**: text read by software from scanned page images; it can drop or
  misread characters.
- **Text layer**: the text stored in the PDF, read by
  `flora_read_pdf_lines()`.
- **Page-image check**: reading the rendered page (`flora_render_pages()`)
  to confirm the text. Every page of a scanned PDF; only flagged pages of a
  born-digital one.
- **Transcription**: the checked text of a scanned treatment,
  `raw/<Family>_transcription.txt`. An `@page <pdf> <printed>` line marks
  each page turn.
- **Segment**: split the treatment's text into taxa, sections (Description,
  Ecology, ...) and paragraphs, each with its page (`flora_segment()`,
  `raw/segment_source.R`).
- **Hand rows**: rows a person or agent writes by hand, for values a parser
  does not reach (`raw/manual_rows.csv`, `flora_hand()`).
- **Source repair**: a correction to the printed or OCR text, with page and
  reason (`raw/source_fixes.csv`).
- **Voucher**: a specimen the treatment cites, such as a type or a figure
  specimen (`raw/<ID>_vouchers.csv`).
- **QA**: the checks run on a finished dataset (`flora_qa()`).
- **Excluded data**: rows that pass the tests but that the build leaves out,
  for example a level not allowed for the trait (`excluded_data` from
  `dataset_process()`).
- **Numbered question**: a decision a curator or botanist must make,
  recorded in the dataset's `metadata.yml` (`questions:`, cited as
  `<ID> question N` or `<ID> qN`).
- **Provisional**: how we score the case for now, until you answer. In
  `SKILL.md` and `references/scoring_rules.md`, a rule marked
  `provisional (<ID> question N)`.
- **Standing rule**: a rule the owner has decided (`SKILL.md`, "Standing
  rules (user decisions)"). Agents do not change it.
- **Regression check**: after a change to the shared scripts or dictionary,
  rebuild every flora dataset (`flora_rebuild()`) and confirm that nothing
  changed outside the intended datasets (`git diff --stat data/`).
- **Upstream trait request**: a character with no trait, proposed to the
  AusTraits Plant Dictionary (APD), from which `config/traits.yml` is
  copied (`inst/notes/upstream_traits/`).
- **Cloud** and **local agent**: a cloud agent (Claude Code on the web,
  Copilot) runs with no flora PDFs and cannot rebuild datasets. A local
  agent runs on a machine with `inst/extdata/myflora/pdf/` filled.
- **Wave** and **run**: a wave is a batch of families processed in parallel
  under one tracking issue, then merged together; the shared reports are
  refreshed after each wave. A run is one family's issue in a wave ("Wave 4,
  run 7 of 8").

## Plain terms in writing

Match the words to the reader:

| Material | Reader | Rule |
| --- | --- | --- |
| Botanist "help wanted", `questions.md`, `flora_summary.md` | Botanists | Plain words only, no code names |
| PR and issue bodies | Owner and curators | Plain term first, then the code name in backticks on first use: "rows copied down from the genus (`rank_scored_from = genus`)". Link this glossary once |
| `SKILL.md`, commit messages, scripts | Agents and maintainers | Code names |

Keep the code names in PR bodies: curators search for them.
