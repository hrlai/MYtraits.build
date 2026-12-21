# Read and use MYtraits

## Load the database

MYtraits has no Zenodo release yet. Skip `load_database()` and the DOI step
in the `traits.use` and `austraits` guides. Read the copy you built instead:

```r
library(tidyverse)
library(traits.use)

MYtraits <- readRDS("export/data/curr/MYtraits.rds")
```

Every `traits.use` function then works on `MYtraits` as it would on a
database loaded from a DOI.

## What is inside

`MYtraits` is a list of tables, in the
[traits.build data model](https://traitecoevo.github.io/traits.build-book/):

```r
names(MYtraits)
```

| Table | Holds |
| :--- | :--- |
| `traits` | One row per trait value: the main table. |
| `locations` | Site names, coordinates and site properties. |
| `contexts` | Context of an observation, such as plot, treatment, time or method. |
| `methods` | How each dataset measured or scored each trait. |
| `excluded_data` | Values removed during the build, with the reason. |
| `taxonomic_updates` | Name changes from `original_name` to `taxon_name`. |
| `taxa` | Family, genus, rank and other details of each taxon. |
| `contributors` | People who contributed each dataset. |
| `sources` | References for each dataset. |
| `definitions` | Trait definitions: label, type, units and allowed values. |
| `build_info` | The version and git commit the database was built from. |

The `traits` table is long: one row per value, with the trait in
`trait_name`. `value` is text for every trait, numeric or categorical, so
convert it before you calculate. Link rows to the other tables by
`dataset_id` and the `*_id` columns.

```r
MYtraits$traits |> count(trait_name, sort = TRUE)
MYtraits$traits |> count(dataset_id, sort = TRUE)
MYtraits$definitions$leaf_length
```

## Common tasks with traits.use

```r
# Find trait names
lookup_trait(MYtraits, "leaf")

# Subset by trait, taxon or dataset; every table stays consistent.
# partial_matches_allowed = FALSE keeps leaf_length only, not
# leaf_length_to_width_ratio.
leaf_length <- MYtraits |>
  extract_trait("leaf_length", partial_matches_allowed = FALSE)
dipterocarps <- MYtraits |> extract_taxa(family = "Dipterocarpaceae")
both_2019 <- MYtraits |> extract_dataset("Both_2019")

# Add coordinates and taxon details to each value. Keep the result apart:
# summarise_database() fails on a database that already has join_taxa()
# columns.
leaf_length_joined <- leaf_length |>
  join_location_coordinates() |>
  join_taxa()

# Summaries and reshaping
summarise_database(leaf_length, "family")
summarise_trait_means(leaf_length) # one row per taxon and trait
trait_pivot_wider(leaf_length) # one column per trait
flatten_database(leaf_length) # one table with all tables joined

# References to cite for the data you use
get_references(both_2019)
```

`?traits.use::extract_trait` and the other help pages list every argument.
The `traits.use`
[README](https://github.com/traitecoevo/traits.use#readme) and the
[austraits tutorial](https://traitecoevo.github.io/austraits/articles/austraits.html)
show more examples. They use AusTraits, but the functions work the same on
MYtraits.

## Before you use the data

- MYtraits is a work in progress. Values, names and traits change between
  builds. Note the version and commit in `MYtraits$build_info` with any
  result.
- Flora values describe a species from herbarium specimens. Field values
  come from measured plants. Check `basis_of_record` and `value_type` before
  you pool them.
- Contact Hao Ran Lai before you use MYtraits in an analysis or a publication,
  and before you share the database or results from it outside the project team.
  Many values still await checking by local experts, and some are pending
  verification. See
  [Before you use MYtraits](README.md#before-you-use-mytraits).
- Work with local researchers in Malaysia where you can. MYtraits strongly
  encourages this, to uphold the capacity-building spirit of the project.
