# MYtraits coverage for taxonomists and botanists


Generated 2026-12-07 by `inst/notes/flora_coverage/flora_summary.qmd` from `export/data/curr/MYtraits.rds` (version 0.0.1, commit 4acefe4). Do not edit by hand.

MYtraits compiles plant trait data for Malaysia from two kinds of source. **Flora** data are characters transcribed from family treatments (Flora of Peninsular Malaysia, Tree Flora of Sabah and Sarawak) and taxon descriptions, so each value describes a species from herbarium specimens. **Field-measured** data come from studies that measured plants in plots, gardens or nurseries. Taxon names are aligned with taxonAlign to the World Checklist of Vascular Plants (WCVP), restricted to taxa with GBIF records in Malaysia, Brunei and Singapore; a taxon is one aligned name, which may be a species, an infraspecific taxon, or a genus or family placeholder (`Genus sp. [...]`).

## Overview

| Source         | Datasets |  Taxa | Species-rank taxa | Families | Traits |    Rows |
|:---------------|---------:|------:|------------------:|---------:|-------:|--------:|
| Flora          |       34 | 2,064 |             1,649 |       30 |    155 |  69,309 |
| Field-measured |       18 |   739 |               671 |       75 |     62 |  41,741 |
| All            |       52 | 2,504 |             2,037 |       85 |    214 | 111,050 |

Every taxon has a family match.

A further 12,185 values were read from the sources but excluded during the build and are not counted above: missing unit conversion (10,393); value out of allowable range (1,604); observation excluded in metadata (169); unsupported trait value (19).

## Flora progress

Family treatments ingested so far. A treatment is one family in one flora, so a family in both floras counts twice. 31 of 156 distinct families are ingested.

| Flora | Family treatments | Ingested | Done (%) |
|:---|---:|---:|---:|
| Flora of Peninsular Malaysia: ferns and lycophytes | 27 | 3 | 11 |
| Flora of Peninsular Malaysia: seed plants | 86 | 14 | 16 |
| Tree Flora of Sabah and Sarawak | 78 | 17 | 22 |
| All | 191 | 34 | 18 |

## Overlap between flora and field data

- **299** taxa have both flora and field-measured data (40% of field-measured taxa, 14% of flora taxa).
- **102** taxon × trait combinations have values from both sources, so flora and field values can be compared directly.
- For taxa in both, the median taxon has 28 flora traits and 13 field-measured traits.

Families with the most taxa in both:

| Family           | Taxa in both |
|:-----------------|-------------:|
| Dipterocarpaceae |           56 |
| Annonaceae       |           38 |
| Meliaceae        |           37 |
| Ebenaceae        |           28 |
| Anacardiaceae    |           15 |
| Fagaceae         |           15 |
| Sapindaceae      |           15 |
| Fabaceae         |           14 |
| Burseraceae      |           13 |
| Sapotaceae       |           13 |

## Coverage by family

The 20 families with the most taxa, of 85. *Taxon × trait* counts the combinations with at least one value. *Fill* is that count as a share of taxa × traits recorded for the family.

| Family           | Taxa | Flora taxa | Field taxa | Traits | Taxon × trait |  Rows | Fill (%) |
|:-----------------|-----:|-----------:|-----------:|-------:|--------------:|------:|---------:|
| Dipterocarpaceae |  310 |        297 |         69 |    102 |          9027 | 24711 |       29 |
| Annonaceae       |  206 |        195 |         49 |     83 |          4287 |  6802 |       25 |
| Moraceae         |  175 |        171 |         16 |     85 |          2510 |  3427 |       17 |
| Meliaceae        |  157 |        151 |         43 |     95 |          4645 |  7177 |       31 |
| Sapotaceae       |  133 |        132 |         14 |    103 |          5021 |  6924 |       37 |
| Ebenaceae        |  124 |        123 |         29 |     86 |          4358 |  8066 |       41 |
| Anacardiaceae    |  118 |        116 |         17 |     94 |          2766 |  3570 |       25 |
| Fagaceae         |  112 |        105 |         22 |     89 |          3602 |  5589 |       36 |
| Sapindaceae      |   98 |         95 |         18 |     94 |          2710 |  4286 |       29 |
| Myristicaceae    |   92 |         82 |         20 |     90 |          2652 |  4509 |       32 |
| Malvaceae        |   81 |         66 |         24 |    107 |          2022 |  3110 |       23 |
| Burseraceae      |   70 |         68 |         15 |     92 |          1763 |  2568 |       27 |
| Fabaceae         |   69 |         58 |         25 |     94 |          1838 |  3296 |       28 |
| Rutaceae         |   68 |         68 |          5 |     86 |          1506 |  2037 |       26 |
| Elaeocarpaceae   |   59 |         58 |          5 |     90 |          2112 |  3162 |       40 |
| Pandanaceae      |   54 |         54 |          0 |     33 |           636 |   939 |       36 |
| Phyllanthaceae   |   48 |          0 |         48 |     35 |           638 |  1933 |       38 |
| Melastomataceae  |   46 |         43 |         12 |     48 |           545 |   816 |       25 |
| Lauraceae        |   41 |          0 |         41 |     34 |           601 |  2051 |       43 |
| Rubiaceae        |   40 |          0 |         40 |     44 |           357 |   854 |       20 |

## Traits with the most taxa

The 20 traits with the most taxa, of 214.

| Trait                          | Taxa | Flora taxa | Field taxa | Families | Datasets |
|:-------------------------------|-----:|-----------:|-----------:|---------:|---------:|
| `plant_growth_form`            | 1999 |       1999 |          0 |       30 |       34 |
| `plant_height`                 | 1678 |       1607 |        106 |       47 |       32 |
| `leaf_shape`                   | 1675 |       1675 |          0 |       28 |       31 |
| `leaf_base_shape`              | 1605 |       1605 |          0 |       27 |       29 |
| `leaf_apex_shape`              | 1560 |       1560 |          0 |       29 |       32 |
| `leaf_compoundness`            | 1504 |       1504 |          0 |       26 |       29 |
| `petiole_length`               | 1493 |       1493 |          0 |       25 |       28 |
| `leaf_length`                  | 1456 |       1456 |          0 |       27 |       31 |
| `leaf_width`                   | 1297 |       1297 |          0 |       25 |       27 |
| `inflorescence_type`           | 1294 |       1294 |          0 |       25 |       27 |
| `plant_diameter_breast_height` | 1286 |       1094 |        259 |       60 |       27 |
| `fruit_type`                   | 1279 |       1279 |          0 |       25 |       28 |
| `fruit_width`                  | 1258 |       1258 |          0 |       24 |       26 |
| `fruit_length`                 | 1219 |       1219 |          0 |       26 |       28 |
| `flower_structural_sex_type`   | 1137 |       1137 |          0 |       21 |       23 |
| `flower_perianth_symmetry`     | 1022 |       1022 |          0 |       16 |       18 |
| `inflorescence_length`         | 1000 |       1000 |          0 |       22 |       25 |
| `flower_fertile_stamens_count` |  942 |        942 |          0 |       23 |       25 |
| `bark_texture`                 |  844 |        844 |          0 |       22 |       24 |
| `bark_colour`                  |  840 |        840 |          0 |       21 |       23 |

The 10 traits with the most field-measured taxa:

| Trait                     | Field taxa | Flora taxa | Datasets |
|:--------------------------|-----------:|-----------:|---------:|
| `leaf_mass_per_area`      |        572 |          0 |        7 |
| `leaf_area`               |        558 |          0 |        6 |
| `leaf_dry_matter_content` |        549 |          0 |        3 |
| `leaf_P_per_dry_mass`     |        384 |          0 |        4 |
| `leaf_N_per_dry_mass`     |        383 |          0 |        6 |
| `leaf_thickness`          |        380 |          0 |        4 |
| `wood_density`            |        363 |          1 |        6 |
| `leaf_dry_mass`           |        352 |          0 |        2 |
| `leaf_Ca_per_dry_mass`    |        297 |          0 |        3 |
| `leaf_K_per_dry_mass`     |        297 |          0 |        3 |
