# 1. Structure

## Where things are

| Path | What it holds |
| :--- | :--- |
| `data/<Author_Year>/` | One folder per source dataset. |
| `data/<Author_Year>/metadata.yml` | How the dataset maps to MYtraits: traits, units, methods, sites, contexts, taxonomic fixes and provenance. |
| `data/<Author_Year>/data.csv` | The cleaned data the build reads. |
| `data/<Author_Year>/raw/` | Source files and the scripts that make `data.csv`, when needed. |
| `config/traits.yml` | Trait definitions, copied from the AusTraits Plant Dictionary. |
| `config/unit_conversions.csv` | Unit conversions applied during the build. |
| `config/taxon_list.csv` | Aligned taxon names and synonym updates. |
| `config/metadata.yml` | Metadata for the database as a whole, including its version. |
| `R/` | Helper functions used by dataset scripts and taxonomy work. |
| `build.R` | The build script. It is generated: do not edit it by hand. |
| `export/data/curr/MYtraits.rds` | The built database. Not tracked by git. |
| `inst/notes/` | Notes and reports for curators, such as this guide. |
| `uvr.toml`, `uvr.lock`, `.r-version` | The pinned R version and package lockfile. |

Dataset folders are named `Author_Year`, after the source. A source split into
several datasets gets a suffix, as in `Both_2019_2`.

Datasets come from two kinds of source:

- **Flora** datasets hold characters transcribed from family treatments of the
  Flora of Peninsular Malaysia and the Tree Flora of Sabah and Sarawak. Each
  value describes a species.
- **Field-measured** datasets come from studies that measured plants in plots,
  gardens or nurseries.

## How a build runs

`build.R` runs these steps:

```mermaid
flowchart TD
  A["config/: schema, traits, units, taxon list"] --> B
  B["For each data/Author_Year/:<br/>dataset_configure(), dataset_process(),<br/>dataset_update_taxonomy()"] --> C
  C["traits.use::bind_databases(): one database"] --> D
  D["build_add_version(): version and git commit"] --> E
  E["saveRDS(): export/data/curr/MYtraits.rds"]
```

1. Load the shared configuration from `config/`.
2. For each dataset, read `metadata.yml` and `data.csv`, standardise traits
   and units, and update taxon names from `config/taxon_list.csv`.
3. Bind all datasets into one database.
4. Add the version from `config/metadata.yml` and the current git commit.
5. Save the database to `export/data/curr/MYtraits.rds`.

The [traits.build book](https://traitecoevo.github.io/traits.build-book/)
explains the data model and each step in detail.

## Further notes

- [Taxonomy](../taxonomy/README.md): how names are aligned, and how to
  rebuild `config/taxon_list.csv`.
- [Flora extraction guide](../../../.github/skills/extract-traits-from-floras-my/README.md):
  how a flora family treatment becomes a dataset.
- [Value audit](../value_audit/README.md): a Shiny app to check flora values
  against the source PDF.
- [Agent instructions](../../../.github/copilot-instructions.md): the full
  conventions for this repository, written for AI agents but useful to
  contributors.
