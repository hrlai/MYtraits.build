# Upstream trait requests

This folder tracks flora characters that MYtraits extracts but cannot map to
a trait in `config/traits.yml`. It ranks them and writes a page,
`requests.md`, that we send to the AusTraits Plant Dictionary (APD) and
`traits.build` maintainers. They update `traits.yml` upstream; we then copy
the file in. Never edit `config/traits.yml` here.

## Files

| File | Edited by | Purpose |
|---|---|---|
| `decisions.csv` | hand | One row per organ + character: what to do with it. |
| `requests.qmd` | hand (rarely) | Pools the unmapped terms, joins decisions, renders the three outputs. |
| `unmapped_pooled.csv` | Quarto | Every pooled organ + character with counts, example and decision. |
| `requests.md` | Quarto | The page sent to APD colleagues. |
| `requests.csv` | Quarto | The same requests, one row per proposed trait, for filtering in R. |
| `README.md` | hand | This file. |

Never edit `unmapped_pooled.csv`, `requests.md` or `requests.csv` by hand.
Quarto overwrites them.

## Render

Run from the project root. Quarto comes with Positron and RStudio; cloud
agents and CI get it from `.github/agent-setup.sh`.

```bash
quarto render inst/notes/upstream_traits/requests.qmd
```

Inputs:

- `data/*/raw/unmapped_terms.csv`, written by the flora extraction skill
  (`flora_unmapped_summary()`).
- `data/*/raw/trait_data.csv`, for the families in each dataset.
- `decisions.csv`.
- `config/traits.yml`, to check each `template_trait` and to show its type,
  units, levels and definition.
- `config/traits.yml` on the austraits.build `develop` branch, to spot
  proposals that now exist upstream. If the download fails, the render log
  warns and the local file is used. `requests.md` states which list it used.

The render log shows how many traits are requested, how many `existing`
pairs are still unmapped (skill fixes), and the top 15 undecided pairs by
taxa, then the same 15 pairs as stub rows to paste into `decisions.csv`.
None of this reaches the page.

## What colleagues see

`requests.md` ranks the requests so the APD maintainer can start with the
cheapest, largest gains:

1. **Clones**: `propose`, tier `easy`, with a `template_trait`. Grouped by
   template, largest group first, so one group is one edit pattern. The
   type column comes from the template in `traits.yml`, not from
   `proposed_type`.
2. **New traits with simple levels**: `propose`, tier `easy`, no template.
3. **Not requested yet**: tiers `medium` and `hard`, listed for information.

A summary table comes first, then the requests with `high_priority = yes`
("priority requests", marked **priority** in the tables) and the five
largest clones ("quick wins"). Flora wording, datasets and template
definitions sit in a collapsed "Evidence" section. Once any row has
`status = sent`, unsent requests are marked **new**.

## Update cycle

Run this after each wave of new flora datasets has merged, on a branch from
`origin/main`. Do not run it on a family branch: parallel branches would
conflict on the generated files. CI renders the report on every PR but
checks that it is up to date only when the PR touches this folder, so the
copy on `main` lags behind new datasets until the next wave.

`.github/workflows/rerender-upstream-traits.yml` does step 1 on the 8th of
each month, or on demand from the Actions tab ("Run workflow"). When the
report changed, it opens a PR from `upstream-traits/rerender` with the
render log in the body. Do steps 2 and 3 on that branch, push, and merge.
While the PR is open, later runs skip.

1. Render `requests.qmd`.
2. Paste the stub rows from the render log into `decisions.csv` and fill
   them in (see below). For the full list, filter `unmapped_pooled.csv` for
   a blank `decision`, sorted by `n_taxa`.
3. Render again. Fix any error it stops on.
4. Commit the whole folder together and open a PR.
5. After the merge, send colleagues a permalink to `requests.md`. On GitHub,
   press `y` on the file page to get it.
6. In `decisions.csv`, set `status = sent` and `sent_date` (YYYY-MM-DD) on
   the rows you sent. Commit.
7. When upstream adds a trait, the page lists it under "Already in the APD".
   Set `status = accepted`, copy the new `config/traits.yml` in, and map the
   trait (skill section "Rerunning processed datasets for a new trait"). If
   upstream declines, set `status = rejected`.

You do not need to decide every pair. Most of the tail has few taxa. Decide
the top of the list and leave the rest blank.

## `decisions.csv` columns

Key: `organ` + `character`, lower case with single spaces, spelled exactly
as in `unmapped_pooled.csv`. Each key appears once.

| Column | Values | Notes |
|---|---|---|
| `organ` | text | From `unmapped_terms.csv`. |
| `character` | text | From `unmapped_terms.csv`. |
| `decision` | `existing`, `propose`, `ignore` | Required. |
| `tier` | `easy`, `medium`, `hard` | Required for `propose`; blank otherwise. |
| `template_trait` | APD trait name | Must exist in `config/traits.yml`. For `existing`, the trait it maps to. For `propose`, the trait the proposal copies. |
| `proposed_name` | new trait name | Required for `propose`. Rows with the same name merge into one request. |
| `proposed_type` | e.g. `numeric (mm)`, `categorical (glabrous / hairy)` | Free text. Shown for proposals without a template; with a template, its first word must match the template's type. |
| `status` | blank, `draft`, `sent`, `accepted`, `rejected` | `accepted` and `rejected` rows leave the request. |
| `sent_date` | YYYY-MM-DD | When the request was sent. |
| `notes` | text | Shown in the request for proposals. Quote it if it has a comma. |
| `high_priority` | `yes` or blank | `yes` lists a `propose` row under "Priority requests", whatever its taxon count. For characters we want added first. |

### Choosing a decision

- `existing`: an APD trait already covers the character. The extraction
  skill should map it; these rows feed a skill fix, not a request.
- `propose`: no APD trait fits and the character is common enough to ask
  for.
- `ignore`: too rare, too family-specific, or not a trait (for example, a
  count of fruit lobes recorded as `fruits | count`).

### Choosing a tier

Only `easy` proposals are requested now (sections 1 and 2 of the page).
`medium` and `hard` are listed under "Not requested yet".

- `easy`: copies an existing APD trait for another organ, so definition,
  type and units follow that template. Example: `flower_petal_hairs` from
  `fruit_surface_hairs`. Set `template_trait`. An `easy` row with no
  template (obvious levels, e.g. `leaf_domatia` absent / present) goes in
  section 2.
- `medium`: needs a new set of categorical levels, e.g. `leaf_texture`.
- `hard`: needs a new concept or vocabulary, e.g. tertiary venation pattern.

Pick the closest template for the organ type: `fruit_surface_hairs` for
flower parts and bracts, `stem_hairs` for axes (petiole, pedicel,
inflorescence), `petiole_length` or `pedicel_length` for stalk lengths.

## Checks the render runs

It stops when:

- an organ + character appears twice;
- `decision` is not `existing`, `propose` or `ignore`;
- a `propose` row has no valid `tier` or no `proposed_name`;
- `status` is not blank, `draft`, `sent`, `accepted` or `rejected`;
- `high_priority` is not blank or `yes`;
- a `template_trait` is not in `config/traits.yml`;
- a proposal's `proposed_type` (first word) differs from its template's
  type.

## Known limits

- Organ names are not merged across spellings. `style` and `styles` are
  separate pairs; give each its own row.
- The characters `description` and `text` are dropped. They are free-text
  bins, not characters.
- The example is the first clause from the dataset with most taxa. It can
  be uninformative (e.g. "glabrous").
- Families come from family-rank rows in each `trait_data.csv`. A dataset
  without one adds no families.

## Notes for agents

- Edit `decisions.csv` and this README only. Regenerate the rest with
  `quarto render`.
- Do not edit `config/traits.yml`; proposals go upstream.
- `requests.qmd` sets `filter <- dplyr::filter` because `stats::filter`
  masks it when `.Rprofile` loads. Keep that line.
- It reads YAML with `readr::read_file()` then `yaml::yaml.load()`.
  `yaml::read_yaml()` stops at the first non-ASCII character under a POSIX
  locale and silently drops most traits.
- Stage files by path when committing.
