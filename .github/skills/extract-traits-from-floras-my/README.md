# Flora extraction: a guide for people

This folder holds the `extract-traits-from-floras-my` skill. It turns one
family treatment of the Flora of Peninsular Malaysia (FPM) or the Tree Flora
of Sabah and Sarawak (TFSS) into one dataset, `data/<Author_Year>/`.

[`SKILL.md`](SKILL.md) is written for agents. It holds every rule. This
README lists the commands, in order, and links each step to the part of
`SKILL.md` that explains its decisions. It does not repeat the rules.

## Setup

- Install the packages from the lockfile: `uvr sync`. See "Environment" in
  [`.github/copilot-instructions.md`](../../copilot-instructions.md).

- Start R in the repository root, so that `.Rprofile` runs. It links the uvr
  library, loads `traits.build` and sets a UTF-8 locale. If it warns that it
  could not, set `LANG=C.UTF-8` first: under the C locale R reads only part
  of `config/traits.yml` and gives no error.

- Run scripts with `uvr run <file.R>`. `Rscript` may not be on `PATH`.

- PDFs go in `inst/extdata/myflora/pdf/FPM/<Family>.pdf` and
  `inst/extdata/myflora/pdf/TFSS/<Family>.pdf`. `flora_fetch()` puts them
  there. Text layers are cached in `inst/extdata/myflora/text/`. Both
  folders are git-ignored.

- **Never commit PDFs or page images.** Pre-commit refuses them.

- Work on a branch named as the dataset ID, from `origin/main`:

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
minutes. If it fails, stop and try later. Look up the PDF's `text_layer`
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
sources `segment_source.R` and the shared scripts, scores each description,
copies family and genus values down, and writes `raw/trait_data.csv`,
`raw/unmapped_terms.csv` and `raw/taxon_flags.csv`. A family of one to three
taxa needs no segmenter: write the rows with `flora_hand()`
(`scripts/flora_hand.R`; `data/Yao_2010`).

```bash
uvr run data/<ID>/raw/build_trait_data.R
```

Values from Ecology, Notes and other later sections go in
`raw/manual_rows.csv`. Type and figure specimens go in
`raw/<ID>_vouchers.csv`, by hand. Decisions: steps
[4](SKILL.md#4-parse-descriptions-b-with-g-helpers),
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

It writes `data/<ID>/data.csv`. Unmapped rows stay in `raw/trait_data.csv`.
Decisions: [step 9](SKILL.md#9-datacsv-g).

### 6. Write `metadata.yml`

Copy the closest example's `metadata.yml` and edit it by hand. Keep no
generator script. Then register the dataset in `build.R`:

```bash
uvr run .github/scripts/setup_pipeline.R
```

Decisions: [step 10](SKILL.md#10-metadatayml-b).

### 7. QA

```r
source(file.path(S, "flora_qa.R"))
qa <- flora_qa("<ID>")
```

Read every table it prints. Decisions:
[step 11](SKILL.md#11-qa-and-build-checks-g).

### 8. Test the dataset

```r
flora_dataset_test("<ID>") # from flora_qa.R
```

It prints the number of failed tests and their messages, without the long
progress log of `traits.build::dataset_test()`.

### 9. Process the dataset

The same calls as in `build.R`:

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
| A born-digital FPM PDF | `data/DeKok_2023` | scripted clause parser on the text layer |
| A large TFSS treatment | `data/Ashton_2004` | 267 species in one run |
| Ferns | `data/Jaman_2020` | fern organs as leaf and leaflet traits |
| Compound leaves | `data/Hou_2000` | leaf, leaflet and pinna sentences |

`SKILL.md` lists every finished dataset and what each shows.

## What an LLM does, and how to audit it

An agent (an LLM) does three things a script cannot check alone. Each leaves
a trace a person can audit.

| LLM step | How to audit it |
| --- | --- |
| Transcribing scanned pages | `raw/<Family>_transcription.txt` is committed. An `@page <pdf> <printed>` marker starts each page, so any line can be checked against that page image. `flora_compare_numbers()` lists every number that differs from the PDF's OCR layer. |
| Writing the family parser (`raw/segment_source.R`, `raw/build_trait_data.R`) | Every row of `raw/trait_data.csv` carries the verbatim clause (`trait_value_raw`) and its page (`pdf_page`, `printed_page`). Sample rows and read the clause. Unscored clauses stay in the file as unmapped rows. |
| Hand rows (`raw/manual_rows.csv`, `flora_hand()` rows, vouchers) | Same columns: verbatim clause and page on every row. |

`flora_qa()` and `flora_dataset_test()` catch format errors, not misreads.
Judgement calls are numbered questions in `metadata.yml`, collected for
botanists in
[`inst/notes/flora_questions/`](../../../inst/notes/flora_questions/).

## AusTraits and MYtraits conventions

MYtraits started from the AusTraits flora skills. Where the two differ:

| Topic | AusTraits | MYtraits (rule in `SKILL.md`) |
| --- | --- | --- |
| Names | APC / APNI, aligned with APCalign | Kept as printed; aligned afterwards with taxonAlign (step 11) |
| Seasons | Southern-hemisphere seasons | Aseasonal tropics: months only as printed (standing rules) |
| Habit | Shrubs, herbs, geophytes, mallee | Mostly trees; also climbers, ferns, aquatics (step 4) |
| Fire | Many fire traits | None; other cues kept (standing rules) |
| Ecology text | Habitat and soil scored | Altitude and habitat have no trait: unmapped (step 6) |
| Regions | Australian state | The treatment's scope (standing rules, "Regions") |
| Candidate traits | Every character a candidate trait | No invented traits: unmapped rows (standing rules) |
| Infrageneric groups, excluded species | Rare | Common; group copy-down, excluded species flagged (steps 3 to 5) |
| Data shape | Wide, via `convert-raw-data-file-into-data-csv` | Long `data.csv` from `flora_make_data()` (step 9) |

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
  "suggests". Hedged claims are not scored by default (`flora_hedge_re`).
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
  `SKILL.md`, a rule marked `provisional (<ID> question N)`.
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
