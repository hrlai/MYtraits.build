# Taxonomy: rebuilding the taxon list

This folder documents how MYtraits aligns and updates taxon names, and how to
rebuild `config/taxon_list.csv`. It is written for curators and AI agents.

## Background

There is no complete checklist of the Malaysian flora yet. Until there is,
MYtraits uses a stand-in reference: the World Checklist of Vascular Plants
(WCVP, Royal Botanic Gardens, Kew), restricted to the taxa GBIF has occurrence
records of in Malaysia (`MY`), Brunei (`BN`) and Singapore (`SG`). Each kept
accepted name keeps all its synonyms, so an older name in a dataset still
updates to the current one.

The reference is built with
[taxonAlign.dataprep](https://github.com/traitecoevo/taxonAlign.dataprep) and
names are matched with [taxonAlign](https://github.com/traitecoevo/taxonAlign).
This follows the AusTraits workflow, which uses APCalign with the Australian
Plant Census.

The reference takes its taxonomy from WCVP. For example, WCVP v16 splits
*Shorea* (into *Anthoshorea*, *Rubroshorea*, *Richetia* and others) and moves
most *Cyathea* species to *Alsophila*, *Sphaeropteris* and *Gymnosphaera*.
`original_name` always keeps the name as printed.

The reference (`inst/taxonomy/taxonomic_reference.parquet`) is git-ignored.
On a new machine, build it first with `build_mytraits_reference()` (about 5
minutes the first time, for a 90 MB WCVP download, which is cached).

The GBIF names come from `inst/notes/taxonomy/gbif_names/`, fetched on
2026-11-16 (32,340 names for Malaysia, 6,307 for Brunei, 7,852 for
Singapore), so every machine builds the same reference. Do not fetch them
again for now. GBIF has since limited a request to 1,000 names, and
taxonAlign.dataprep stops after the first request. From 2026-12-28 to
2027-01-01 the alignment workflow used such a cut-off list, and some names
matched the wrong record (#378). `build_mytraits_reference()` now stops when
a list is that short. Once taxonAlign.dataprep handles the limit, delete the
three files, rebuild, and commit the new ones.

### How names are matched

`build_align_taxon_names()` aligns each name in two passes:

1. Against the MY/BN/SG reference, with fuzzy matching.
2. Names that pass 1 matched only fuzzily, only to genus or family, or not at
   all are matched again against the whole WCVP, exact matches only. An exact
   match replaces the pass-1 result.

Fuzzy matching against the whole WCVP is avoided on purpose: it finds
look-alike names in unrelated genera from other continents (for example
*Shorea parviflora* to *Sloanea parviflora*).

## How names flow through the build

1. A dataset's `data.csv` keeps names as printed in the source
   (`original_name`).
2. **Alignment** (spelling, formatting, `Genus sp.` names) is recorded per
   dataset in `metadata.yml` under `taxonomic_updates`, one `find` /
   `replace` / `reason` / `taxonomic_resolution` entry per name, as in
   AusTraits. `build_align_taxon_names()` writes these.
3. **Updating** an aligned name to its currently accepted name (synonymy) is
   done by `config/taxon_list.csv`, keyed by `aligned_name`.
   `build_update_taxon_list()` writes it.
4. `traits.build::dataset_update_taxonomy()` in `build.R` applies both.

Never put spelling fixes in `config/taxon_list.csv`. Never put synonym
updates in `metadata.yml`.

## Files

| File | Purpose |
|---|---|
| `R/build_taxonomic_reference.R` | `build_mytraits_reference()` builds the reference; `load_mytraits_resources()` loads it for taxonAlign. |
| `R/build_align_taxon_names.R` | `build_align_taxon_names()` writes a dataset's `taxonomic_updates`. |
| `R/build_update_taxon_list.R` | `build_update_taxon_list()` writes `config/taxon_list.csv`. |
| `R/list_doubtful_names.R` | `list_doubtful_names()` lists exact matches that may be wrong; holds the table of old families. |
| `inst/taxonomy/taxonomic_reference.parquet` | The reference used for matching. |
| `inst/notes/taxonomy/gbif_names/` | Names GBIF records in each country, as fetched by taxonAlign.dataprep. |
| `config/taxon_list.csv` | One row per aligned name, with its accepted name and identifiers. |
| `inst/notes/taxonomy/rebuild_taxon_list.R` | Runs the whole rebuild. |
| `.github/scripts/align_taxonomy.R` | Aligns after merge, for `align-taxonomy.yml`. |
| `.github/scripts/test-doubtful-names.R` | Checks `list_doubtful_names()` on a small reference; run by `check-pr.yml`. |

## Add a new dataset's names

Run once `dataset_process()` passes. Either the `dataset_process()` output
or a whole compiled database works as `database`; the functions use only the
rows of the dataset (or datasets) it holds.

```r
source("R/build_taxonomic_reference.R")
source("R/build_align_taxon_names.R")
source("R/build_update_taxon_list.R")

resources <- load_mytraits_resources()  # a few minutes; load once
processed <- dataset_process("data/<dataset_id>/data.csv", ...)  # as in build.R

aligned <- build_align_taxon_names(processed, "<dataset_id>", resources)
dplyr::filter(aligned, is.na(replace) | chars_changed > 0)  # review these
```

Review the alignments (next section). Then rerun `dataset_process()` so the
aligned names reach `taxonomic_updates`, and add them to the taxon list:

```r
processed <- dataset_process("data/<dataset_id>/data.csv", ...)
build_update_taxon_list(processed, resources)
```

With `replace = FALSE` (the default), only aligned names not yet in
`config/taxon_list.csv` are added. Every name in the dataset should now have
a `family` after `dataset_update_taxonomy()`.

## Alignment after merge

Aligning in a dataset's own PR is best-effort (skill step 11.4): an agent
that cannot build the reference opens its PR without aligning. Every aligned
name gets a family, so a taxon with no `family` in the built database has
not been aligned yet. `unaligned_datasets()` (in
`R/build_align_taxon_names.R`) counts them per dataset.

- `check-pr.yml` writes the counts to each PR's job summary, as a warning.
- `.github/workflows/align-taxonomy.yml`, mode `align`, runs on every push
  to `main` that changes `data/**`, and by hand. It aligns only the datasets
  with taxa that have no family (`.github/scripts/align_taxonomy.R`) and
  opens one PR from `taxonomy/align`. This batches parallel family PRs into
  one `config/taxon_list.csv` change. The PR commits exact matches only. Its
  body lists doubtful exact matches ("Doubtful matches"), fuzzy matches
  (genus-changing ones apart), unmatched names and species names matched only
  to genus or family. Add the right
  entries on its branch ("Review alignments"), rerun `build.R` and push.
  Names left unresolved are listed again in the job summary of later runs,
  which open no PR for them alone.
- Mode `full_rebuild` (by hand only) runs the full rebuild below.

While a PR from either branch is open, the workflow leaves it alone.

## Environment

Building the reference needs network access to:

- `sftp.kew.org`: the WCVP download
- `api.gbif.org`: GBIF occurrence and name queries, only when a list in
  `gbif_names/` is missing

These come from proxy refusals in a cloud session; the list may not be
complete. taxonAlign.dataprep caches the WCVP (about 90 MB) in
`tools::R_user_dir("taxonAlign", "cache")` (`~/.cache/R/taxonAlign` on
Linux). The first build takes
about 5 minutes; later builds reuse the cache.

- **Cloud agents.** A Claude Code cloud environment must allow both hosts
  (`MYtraits-cloud` does). Session command permissions can still block the
  build; then rely on the post-merge workflow. The Copilot coding agent
  needs both hosts in its firewall allowlist (repository settings).
  Containers are ephemeral, so each session pays the first build.
- **GitHub Actions.** Runners have open internet. `align-taxonomy.yml`
  caches the folder above, keyed on the WCVP version and the taxonAlign
  commits in `uvr.lock`.
- **Local agents and curators.** Corporate proxies or firewalls may need
  both hosts allowed. Build the reference once per machine; rebuild it only
  when the reference changes. Never commit the parquet.

## Review alignments

Check every fuzzy match (`chars_changed > 0`) and every name with no match
(`replace` is `NA`, not written). A fuzzy match that changes the genus is
often wrong (*Mesua borneensis* to *Musa borneensis*); one that corrects a
known spelling of the genus is usually right (*Aporusa* to *Aporosa*).

Fix a wrong match by editing its entry in the dataset's `metadata.yml`, or
add an entry for an unmatched name. Use the AusTraits forms:

```yaml
taxonomic_updates:
  - find: Magnolia candolii
    replace: Magnolia candollei
    reason: 'Manual alignment: fuzzy match was to a different taxon (MYtraits curation, 2026-11-09)'
    taxonomic_resolution: species
  - find: Mesua borneensis
    replace: Mesua sp. [Mesua borneensis; Both_2019]
    reason: 'Manual alignment: fuzzy match was to a different taxon (MYtraits curation, 2026-11-09)'
    taxonomic_resolution: genus
```

A name that can only be placed in a genus or family becomes
`Genus sp. [<original name>; <dataset_id>]` or
`Family sp. [<original name>; <dataset_id>]`, with `taxonomic_resolution`
`genus` or `family`. Rerunning `build_align_taxon_names()` keeps manual
entries: it skips names already aligned to a reference name or given a
`taxonomic_resolution`.

### Doubtful matches

Names are matched without their authors, so an exact match can still be to
another plant. `align_taxonomy.R` lists such matches in both modes, under
"Doubtful matches". It only lists them: it changes no match. Many are right.

| `why` | What it means | Example |
|---|---|---|
| `illegitimate` | The match goes through an illegitimate, invalid or misapplied name. | *Connarus monocarpus* L. to *Santaloides minor*, through the later name of Wight & Arn. |
| `several records` | Two authors gave the name to different plants, and the match is not an accepted name itself. | *Ilex macrophylla*: of Blume, now *I. latifolia*, or of Wallich, now *I. malayana* |
| `genus` | The species moves to another genus, and no other species of its printed genus in the dataset does. | *Davallia hymenophylloides* to *Lindsaea pectinata* |
| `family` | The accepted family is not the one the flora treats. One row per genus. | *Fagraea*, treated in Loganiaceae, to Gentianaceae |
| `species elsewhere` | A genus goes to one genus and all its species in the dataset to others. | *Gomphia* to *Ouratea*, its species to *Campylospermum* |
| `old family` | WCVP includes the family in another. | Aceraceae, in Sapindaceae |
| `hybrid` | WCVP writes the name with "×". | *Hibiscus rosa-sinensis*, *Hibiscus* × *rosa-sinensis* in WCVP |

To check a row, compare the author printed in the source with the authors in
`details`. Fix a wrong match in the dataset's `metadata.yml`, as above, with a
`taxonomic_resolution`. Never fix it in `config/taxon_list.csv`: a full
rebuild overwrites that file. For `old family` and `hybrid`, `details` gives
the name to use. For a genus, use the genus its species go to.

`old_families`, in `R/list_doubtful_names.R`, holds the families of the two
floras that WCVP lacks. Add a family there when one turns up under "Unmatched
names". Check the table after a WCVP version change.

Some cases are not listed. A dataset that names no family, such as a field
study, gets no `family` rows. A wrong match that is the only species of its
genus in the dataset, with one record in WCVP, looks like any other synonym.

## Rebuild everything

Do this when the reference changes: a new WCVP version, other countries, or a
new taxonAlign that changes matching, or new GBIF names. Never on a schedule.

Run `align-taxonomy.yml` by hand with mode `full_rebuild` (tick
`bump_taxonalign` to move taxonAlign first; after a WCVP version change,
run it once that change merges). It opens a PR with the `waldo::compare()`
of the two builds and the names to review. Or run it locally:

```bash
uvr run inst/notes/taxonomy/rebuild_taxon_list.R
```

The script rebuilds the reference, aligns every dataset, rebuilds the
database, and rewrites `config/taxon_list.csv` from scratch
(`replace = TRUE`). Before running it, copy `export/data/curr/MYtraits.rds`
aside. Afterwards:

1. Review the names in `inst/taxonomy/alignment_review.csv` (previous
   section) and fix entries in `metadata.yml`.

2. If you fixed any, run `uvr run build.R`, then the call below, then
   `uvr run build.R` again.

   ```r
   build_update_taxon_list(
     readRDS("export/data/curr/MYtraits.rds"), resources, replace = TRUE
   )
   ```

3. Compare with `waldo::compare(old, new)` and review the `git diff` of
   `data/*/metadata.yml` and `config/taxon_list.csv`. Trait values should not
   change; only `taxon_name` and the taxonomy tables should.

To change the WCVP version or the countries, edit `wcvp_version` and the
arguments to `build_mytraits_reference()` in that script. Record the change
in the PR. Pass the same `wcvp_version` to `load_mytraits_resources()`
elsewhere.

## Keeping up with taxonAlign

`taxonAlign` and `taxonAlign.dataprep` change often. In `uvr.toml` they track
their default branches (no `rev`); `uvr.lock` fixes the commit. To move to the
latest commits:

```bash
uvr lock -P taxonAlign -P taxonAlign.dataprep
uvr sync
```

Then run the full rebuild above and report any change in names. The
`full_rebuild` mode of `align-taxonomy.yml` does both steps with
`bump_taxonalign` ticked.

Known upstream issues (as of 2026-11-16). Recheck after each bump:

- `load_WCVP()` does not read WCVP's distributions, so the taxon list has no
  `taxon_distribution`. It has no `establishment_means` either.
- WCVP has no family records. taxonAlign adds one per family when it
  prepares the resources, with `taxon_ID`
  `"<taxonomic_dataset>_family_<family>"` (here `WCVP_family_Lauraceae`)
  and no IPNI ID.

## To explore: World Flora Online

An earlier MYtraits workflow aligned names to World Flora Online (WFO) with the
WorldFlora package. It was retired in favour of taxonAlign. WFO is worth
exploring as a reference source for taxonAlign: it is the global consensus
flora, and regional treatments (such as the Flora of Peninsular Malaysia) may
feed into it. Proposal to the taxonAlign maintainers: add a
`load_WFO()` to taxonAlign.dataprep, alongside `load_WCVP()` and
`load_CatalogueOfLife()`.
