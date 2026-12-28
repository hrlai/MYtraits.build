# MYtraits coverage for taxonomists and botanists


Generated 2026-12-28 by `inst/notes/flora_coverage/flora_summary.qmd` from `export/data/curr/MYtraits.rds` (version 0.0.1, commit d62618b). Do not edit by hand.

MYtraits compiles plant trait data for Malaysia from two kinds of source. **Flora** data are characters transcribed from family treatments (Flora of Peninsular Malaysia, Tree Flora of Sabah and Sarawak) and taxon descriptions, so each value describes a species from herbarium specimens. **Field-measured** data come from studies that measured plants in plots, gardens or nurseries. Taxon names are aligned with taxonAlign to the World Checklist of Vascular Plants (WCVP), restricted to taxa with GBIF records in Malaysia, Brunei and Singapore; a taxon is one aligned name, which may be a species, an infraspecific taxon, or a genus or family placeholder (`Genus sp. [...]`).

## Overview

| Source         | Datasets |  Taxa | Species-rank taxa | Families | Traits |    Rows |
|:---------------|---------:|------:|------------------:|---------:|-------:|--------:|
| Flora          |       58 | 2,994 |             2,333 |       54 |    177 | 111,377 |
| Field-measured |       18 |   739 |               671 |       75 |     62 |  41,741 |
| All            |       76 | 3,343 |             2,633 |       87 |    236 | 153,118 |

Every taxon has a family match.

A further 12,179 values were read from the sources but excluded during the build and are not counted above: missing unit conversion (10,393); value out of allowable range (1,611); observation excluded in metadata (169); unsupported trait value (6).

## Flora progress

Family treatments ingested so far. A treatment is one family in one flora, so a family in both floras counts twice. 51 of 156 distinct families are ingested.

| Flora | Family treatments | Ingested | Done (%) |
|:---|---:|---:|---:|
| Flora of Peninsular Malaysia: ferns and lycophytes | 27 | 3 | 11 |
| Flora of Peninsular Malaysia: seed plants | 86 | 19 | 22 |
| Tree Flora of Sabah and Sarawak | 78 | 36 | 46 |
| All | 191 | 58 | 30 |

## Overlap between flora and field data

- **390** taxa have both flora and field-measured data (53% of field-measured taxa, 13% of flora taxa).
- **135** taxon × trait combinations have values from both sources, so flora and field values can be compared directly.
- For taxa in both, the median taxon has 30 flora traits and 12 field-measured traits.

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

The 20 families with the most taxa, of 87. *Taxon × trait* counts the combinations with at least one value. *Fill* is that count as a share of taxa × traits recorded for the family.

| Family           | Taxa | Flora taxa | Field taxa | Traits | Taxon × trait |  Rows | Fill (%) |
|:-----------------|-----:|-----------:|-----------:|-------:|--------------:|------:|---------:|
| Dipterocarpaceae |  310 |        297 |         69 |    104 |          9232 | 25081 |       29 |
| Myrtaceae        |  249 |        244 |         35 |    105 |          7031 |  9428 |       27 |
| Annonaceae       |  206 |        195 |         49 |     84 |          4452 |  6981 |       26 |
| Myristicaceae    |  198 |        196 |         20 |     92 |          6126 | 11612 |       34 |
| Moraceae         |  179 |        175 |         16 |     87 |          3507 |  4742 |       23 |
| Meliaceae        |  157 |        151 |         43 |     96 |          4781 |  7326 |       32 |
| Sapotaceae       |  133 |        132 |         14 |    105 |          5066 |  6975 |       36 |
| Ebenaceae        |  124 |        123 |         29 |     88 |          4426 |  8139 |       41 |
| Anacardiaceae    |  118 |        116 |         17 |     95 |          2868 |  3682 |       26 |
| Fagaceae         |  112 |        105 |         22 |     89 |          3604 |  5592 |       36 |
| Sapindaceae      |   98 |         95 |         18 |     95 |          2754 |  4334 |       30 |
| Lamiaceae        |   89 |         89 |          4 |    112 |          2368 |  3285 |       24 |
| Malvaceae        |   81 |         66 |         24 |    108 |          2127 |  3220 |       24 |
| Burseraceae      |   70 |         68 |         15 |     93 |          1783 |  2595 |       27 |
| Fabaceae         |   69 |         58 |         25 |     95 |          1849 |  3317 |       28 |
| Apocynaceae      |   69 |         68 |          6 |    108 |          1656 |  2305 |       22 |
| Rutaceae         |   69 |         69 |          5 |     92 |          1572 |  2110 |       25 |
| Polygalaceae     |   63 |         61 |          7 |    107 |          2130 |  2892 |       32 |
| Elaeocarpaceae   |   59 |         58 |          5 |     91 |          2173 |  3223 |       40 |
| Celastraceae     |   54 |         54 |          4 |    103 |          1366 |  1748 |       25 |

## Traits with the most taxa

The 20 traits with the most taxa, of 236.

| Trait                          | Taxa | Flora taxa | Field taxa | Families | Datasets |
|:-------------------------------|-----:|-----------:|-----------:|---------:|---------:|
| `plant_growth_form`            | 2929 |       2929 |          0 |       54 |       58 |
| `leaf_shape`                   | 2490 |       2490 |          0 |       51 |       55 |
| `leaf_base_shape`              | 2377 |       2377 |          0 |       50 |       53 |
| `leaf_compoundness`            | 2357 |       2357 |          0 |       50 |       53 |
| `plant_height`                 | 2322 |       2259 |        106 |       62 |       56 |
| `petiole_length`               | 2268 |       2268 |          0 |       48 |       52 |
| `leaf_length`                  | 2223 |       2223 |          0 |       50 |       55 |
| `leaf_apex_shape`              | 2216 |       2216 |          0 |       51 |       56 |
| `leaf_width`                   | 2055 |       2055 |          0 |       48 |       51 |
| `inflorescence_type`           | 1942 |       1942 |          0 |       49 |       51 |
| `fruit_type`                   | 1886 |       1886 |          0 |       49 |       50 |
| `fruit_width`                  | 1861 |       1861 |          0 |       47 |       50 |
| `flower_structural_sex_type`   | 1792 |       1792 |          0 |       44 |       46 |
| `plant_diameter_breast_height` | 1700 |       1532 |        259 |       67 |       49 |
| `fruit_length`                 | 1657 |       1657 |          0 |       47 |       51 |
| `inflorescence_length`         | 1495 |       1495 |          0 |       42 |       46 |
| `flower_perianth_symmetry`     | 1483 |       1483 |          0 |       39 |       39 |
| `leaf_margin`                  | 1447 |       1447 |          0 |       46 |       50 |
| `bark_texture`                 | 1361 |       1361 |          0 |       44 |       48 |
| `bark_colour`                  | 1353 |       1353 |          0 |       43 |       47 |

The 10 traits with the most field-measured taxa:

| Trait                     | Field taxa | Flora taxa | Datasets |
|:--------------------------|-----------:|-----------:|---------:|
| `leaf_mass_per_area`      |        572 |          0 |        7 |
| `leaf_area`               |        558 |          0 |        6 |
| `leaf_dry_matter_content` |        549 |          0 |        3 |
| `leaf_P_per_dry_mass`     |        384 |          0 |        4 |
| `leaf_N_per_dry_mass`     |        383 |          0 |        6 |
| `leaf_thickness`          |        380 |          0 |        4 |
| `wood_density`            |        363 |          4 |        8 |
| `leaf_dry_mass`           |        352 |          0 |        2 |
| `leaf_Ca_per_dry_mass`    |        297 |          0 |        3 |
| `leaf_K_per_dry_mass`     |        297 |          0 |        3 |

## Flora treatments ranked by expected overlap gain

The **expected gain** of a treatment is the number of field-measured taxa (species rank or below) that have no flora data, are in the treatment’s family, and come from a field dataset in the treatment’s region. Flora of Peninsular Malaysia (FPM) treatments count Peninsular field datasets; Tree Flora of Sabah and Sarawak (TFSS) treatments count Sabah and Sarawak field datasets. Treatments with older family concepts (TFSS Sterculiaceae, Ulmaceae and Leguminosae-Caesalpinioideae, FPM Apocynaceae subfamilies) are matched by genus. TFSS Malvaceae, in the narrow sense, is not matched.

Treatments not yet extracted, with an expected gain of 3 or more:

| Treatment            | Pages | Text layer   | Expected gain | Gain per 100 pp |
|:---------------------|------:|:-------------|--------------:|----------------:|
| FPM Meliaceae (2013) |   244 | born_digital |             4 |             1.6 |

- **Calibration:** in the treatments already extracted, 301 of 314 field taxa matched by family and region (96%) have flora data.
- **281** field-measured taxa with no flora data fall in no FPM or TFSS treatment.

Expected and actual gain of each wave ranked in advance. Both count field taxa with no flora data from datasets outside the wave. *Expected* counts those matched to the treatment by family and region. *Actual* counts those that now have flora data from the dataset, in any region. Datasets in one wave can share taxa.

| Wave | Dataset             | Treatment                    | Expected | Actual |
|-----:|:--------------------|:-----------------------------|---------:|-------:|
|    4 | Ng_2002             | TFSS Ebenaceae (2002)        |       13 |     21 |
|    4 | DeKok_2023          | FPM Ebenaceae (2023)         |       17 |     24 |
|    4 | Mabberley_2007      | TFSS Meliaceae (2007)        |       29 |     34 |
|    4 | Kochummen_1996      | TFSS Anacardiaceae (1996)    |       11 |     14 |
|    4 | Wilkie_2011         | TFSS Sterculiaceae (2011)    |        7 |      8 |
|    4 | Chai_2002           | TFSS Sapotaceae (2002)       |        9 |     12 |
|    4 | DeWilde_2000        | TFSS Myristicaceae (2000)    |        7 |      8 |
|    4 | Ashton_2011         | TFSS Myrtaceae (2011)        |       24 |     29 |
|    5 | Pinard_2002         | TFSS Lecythidaceae (2002)    |        5 |      6 |
|    5 | Kochummen_1995_2    | TFSS Celastraceae (1995)     |        3 |      5 |
|    5 | Tipot_1995          | TFSS Olacaceae (1995)        |        2 |      3 |
|    5 | Phoon_2012          | FPM Olacaceae (2012)         |        2 |      3 |
|    5 | SyahidaEmiza_2013   | FPM Pandaceae (2013)         |        2 |      2 |
|    5 | Tawan_2004          | TFSS Thymelaeaceae (2004)    |        3 |      5 |
|    5 | Middleton_2004      | TFSS Apocynaceae (2004)      |        3 |      5 |
|    5 | Prance_2012_2       | FPM Lecythidaceae (2012)     |        2 |      3 |
|    5 | Chung_1995          | TFSS Cornaceae (1995)        |        1 |      1 |
|    5 | DeWilde_2021        | FPM Cornaceae (2021)         |        2 |      1 |
|    5 | Berhaman_1995_2     | TFSS Alangiaceae (1995)      |        1 |      1 |
|    5 | Soepadmo_1996       | TFSS Ulmaceae (1996)         |        2 |      3 |
|    5 | DeWilde_2007        | TFSS Polygalaceae (2007)     |        3 |      4 |
|    5 | Bramley_2011        | TFSS Lamiaceae (2011)        |        3 |      4 |
|    5 | Kiew_2002           | TFSS Oleaceae (2002)         |        2 |      2 |
|    5 | Wong_1995           | TFSS Anisophylleaceae (1995) |        1 |      2 |
|    5 | Pereira_1996        | TFSS Crypteroniaceae (1996)  |        1 |      1 |
|    5 | Wong_1995_2         | TFSS Hypericaceae (1995)     |        1 |      1 |
|    5 | Bojo_1995           | TFSS Sonneratiaceae (1995)   |        1 |      1 |
|    5 | Schirarend_1995     | TFSS Rhamnaceae (1995)       |        1 |      1 |
|    5 | Kulip_1995          | TFSS Simaroubaceae (1995)    |        1 |      2 |
|    5 | SyahidaEmiza_2013_2 | FPM Opiliaceae (2013)        |        1 |      1 |
