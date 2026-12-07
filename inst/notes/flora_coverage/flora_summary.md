# MYtraits coverage for taxonomists and botanists


Generated 2026-12-07 by `inst/notes/flora_coverage/flora_summary.qmd` from `export/data/curr/MYtraits.rds` (version 0.0.1, commit eac1945). Do not edit by hand.

MYtraits compiles plant trait data for Malaysia from two kinds of source. **Flora** data are characters transcribed from family treatments (Flora of Peninsular Malaysia, Tree Flora of Sabah and Sarawak) and taxon descriptions, so each value describes a species from herbarium specimens. **Field-measured** data come from studies that measured plants in plots, gardens or nurseries. Taxon names are aligned with taxonAlign to the World Checklist of Vascular Plants (WCVP), restricted to taxa with GBIF records in Malaysia, Brunei and Singapore; a taxon is one aligned name, which may be a species, an infraspecific taxon, or a genus or family placeholder (`Genus sp. [...]`).

## Overview

| Source         | Datasets |  Taxa | Species-rank taxa | Families | Traits |    Rows |
|:---------------|---------:|------:|------------------:|---------:|-------:|--------:|
| Flora          |       36 | 2,422 |             1,929 |       31 |    159 |  83,937 |
| Field-measured |       18 |   739 |               671 |       75 |     62 |  41,741 |
| All            |       54 | 2,824 |             2,280 |       85 |    218 | 125,678 |

Every taxon has a family match.

A further 12,185 values were read from the sources but excluded during the build and are not counted above: missing unit conversion (10,393); value out of allowable range (1,604); observation excluded in metadata (169); unsupported trait value (19).

## Flora progress

Family treatments ingested so far. A treatment is one family in one flora, so a family in both floras counts twice. 32 of 156 distinct families are ingested.

| Flora | Family treatments | Ingested | Done (%) |
|:---|---:|---:|---:|
| Flora of Peninsular Malaysia: ferns and lycophytes | 27 | 3 | 11 |
| Flora of Peninsular Malaysia: seed plants | 86 | 14 | 16 |
| Tree Flora of Sabah and Sarawak | 78 | 19 | 24 |
| All | 191 | 36 | 19 |

## Overlap between flora and field data

- **337** taxa have both flora and field-measured data (46% of field-measured taxa, 14% of flora taxa).
- **110** taxon × trait combinations have values from both sources, so flora and field values can be compared directly.
- For taxa in both, the median taxon has 28 flora traits and 13 field-measured traits.

Families with the most taxa in both:

| Family           | Taxa in both |
|:-----------------|-------------:|
| Dipterocarpaceae |           56 |
| Annonaceae       |           38 |
| Meliaceae        |           37 |
| Myrtaceae        |           30 |
| Ebenaceae        |           28 |
| Myristicaceae    |           18 |
| Anacardiaceae    |           15 |
| Fagaceae         |           15 |
| Sapindaceae      |           15 |
| Fabaceae         |           14 |

## Coverage by family

The 20 families with the most taxa, of 85. *Taxon × trait* counts the combinations with at least one value. *Fill* is that count as a share of taxa × traits recorded for the family.

| Family           | Taxa | Flora taxa | Field taxa | Traits | Taxon × trait |  Rows | Fill (%) |
|:-----------------|-----:|-----------:|-----------:|-------:|--------------:|------:|---------:|
| Dipterocarpaceae |  310 |        297 |         69 |    102 |          9027 | 24711 |       29 |
| Myrtaceae        |  249 |        244 |         35 |    104 |          6811 |  9189 |       26 |
| Annonaceae       |  206 |        195 |         49 |     83 |          4287 |  6802 |       25 |
| Myristicaceae    |  198 |        196 |         20 |     91 |          6122 | 11592 |       34 |
| Moraceae         |  175 |        171 |         16 |     85 |          2510 |  3427 |       17 |
| Meliaceae        |  157 |        151 |         43 |     95 |          4646 |  7178 |       31 |
| Sapotaceae       |  133 |        132 |         14 |    103 |          5021 |  6924 |       37 |
| Ebenaceae        |  124 |        123 |         29 |     86 |          4358 |  8066 |       41 |
| Anacardiaceae    |  118 |        116 |         17 |     94 |          2766 |  3570 |       25 |
| Fagaceae         |  112 |        105 |         22 |     89 |          3602 |  5589 |       36 |
| Sapindaceae      |   98 |         95 |         18 |     94 |          2710 |  4286 |       29 |
| Malvaceae        |   81 |         66 |         24 |    107 |          2022 |  3110 |       23 |
| Burseraceae      |   70 |         68 |         15 |     92 |          1763 |  2568 |       27 |
| Fabaceae         |   69 |         58 |         25 |     94 |          1838 |  3296 |       28 |
| Rutaceae         |   68 |         68 |          5 |     86 |          1506 |  2037 |       26 |
| Elaeocarpaceae   |   59 |         58 |          5 |     90 |          2112 |  3162 |       40 |
| Pandanaceae      |   54 |         54 |          0 |     33 |           636 |   939 |       36 |
| Phyllanthaceae   |   48 |          0 |         48 |     35 |           638 |  1933 |       38 |
| Melastomataceae  |   46 |         43 |         12 |     48 |           545 |   816 |       25 |
| Lauraceae        |   41 |          0 |         41 |     34 |           601 |  2051 |       43 |

## Traits with the most taxa

The 20 traits with the most taxa, of 218.

| Trait                          | Taxa | Flora taxa | Field taxa | Families | Datasets |
|:-------------------------------|-----:|-----------:|-----------:|---------:|---------:|
| `plant_growth_form`            | 2357 |       2357 |          0 |       31 |       36 |
| `leaf_shape`                   | 2014 |       2014 |          0 |       29 |       33 |
| `plant_height`                 | 1948 |       1878 |        106 |       47 |       34 |
| `leaf_base_shape`              | 1924 |       1924 |          0 |       28 |       31 |
| `leaf_compoundness`            | 1846 |       1846 |          0 |       27 |       31 |
| `petiole_length`               | 1821 |       1821 |          0 |       26 |       30 |
| `leaf_apex_shape`              | 1811 |       1811 |          0 |       30 |       34 |
| `leaf_length`                  | 1797 |       1797 |          0 |       28 |       33 |
| `leaf_width`                   | 1636 |       1636 |          0 |       26 |       29 |
| `fruit_width`                  | 1541 |       1541 |          0 |       25 |       28 |
| `inflorescence_type`           | 1493 |       1493 |          0 |       26 |       29 |
| `fruit_type`                   | 1492 |       1492 |          0 |       26 |       29 |
| `fruit_length`                 | 1418 |       1418 |          0 |       27 |       30 |
| `plant_diameter_breast_height` | 1408 |       1223 |        259 |       60 |       28 |
| `flower_structural_sex_type`   | 1361 |       1361 |          0 |       22 |       24 |
| `flower_perianth_symmetry`     | 1244 |       1244 |          0 |       17 |       19 |
| `inflorescence_length`         | 1233 |       1233 |          0 |       23 |       27 |
| `leaf_phyllotaxis`             | 1098 |       1098 |          0 |       21 |       25 |
| `flower_fertile_stamens_count` | 1093 |       1093 |          0 |       24 |       27 |
| `bark_texture`                 | 1092 |       1092 |          0 |       23 |       26 |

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

## Flora treatments ranked by expected overlap gain

The **expected gain** of a treatment is the number of field-measured taxa (species rank or below) that have no flora data, are in the treatment’s family, and come from a field dataset in the treatment’s region. Flora of Peninsular Malaysia (FPM) treatments count Peninsular field datasets; Tree Flora of Sabah and Sarawak (TFSS) treatments count Sabah and Sarawak field datasets. Treatments with older family concepts (TFSS Sterculiaceae, Ulmaceae and Leguminosae-Caesalpinioideae, FPM Apocynaceae subfamilies) are matched by genus. TFSS Malvaceae, in the narrow sense, is not matched.

Treatments not yet extracted, with an expected gain of 3 or more:

| Treatment                 | Pages | Text layer   | Expected gain | Gain per 100 pp |
|:--------------------------|------:|:-------------|--------------:|----------------:|
| TFSS Lecythidaceae (2002) |    36 | born_digital |             5 |            13.9 |
| FPM Meliaceae (2013)      |   244 | born_digital |             4 |             1.6 |
| TFSS Celastraceae (1995)  |    55 | born_digital |             3 |             5.5 |
| TFSS Thymelaeaceae (2004) |    61 | born_digital |             3 |             4.9 |
| TFSS Apocynaceae (2004)   |    71 | born_digital |             3 |             4.2 |
| TFSS Polygalaceae (2007)  |    88 | born_digital |             3 |             3.4 |
| TFSS Lamiaceae (2011)     |    98 | born_digital |             3 |             3.1 |

- **Calibration:** in the treatments already extracted, 261 of 273 field taxa matched by family and region (96%) have flora data.
- **289** field-measured taxa with no flora data fall in no FPM or TFSS treatment.

Expected and actual gain of each wave ranked in advance. Both count field taxa with no flora data from datasets outside the wave. *Expected* counts those matched to the treatment by family and region. *Actual* counts those that now have flora data from the dataset, in any region. Datasets in one wave can share taxa.

| Wave | Dataset        | Treatment                 | Expected | Actual |
|-----:|:---------------|:--------------------------|---------:|-------:|
|    4 | Ng_2002        | TFSS Ebenaceae (2002)     |       13 |     21 |
|    4 | DeKok_2023     | FPM Ebenaceae (2023)      |       17 |     24 |
|    4 | Mabberley_2007 | TFSS Meliaceae (2007)     |       29 |     34 |
|    4 | Kochummen_1996 | TFSS Anacardiaceae (1996) |       11 |     14 |
|    4 | Wilkie_2011    | TFSS Sterculiaceae (2011) |        7 |      8 |
|    4 | Chai_2002      | TFSS Sapotaceae (2002)    |        9 |     12 |
|    4 | DeWilde_2000   | TFSS Myristicaceae (2000) |        7 |      8 |
|    4 | Ashton_2011    | TFSS Myrtaceae (2011)     |       24 |     29 |
