# MYtraits coverage for taxonomists and botanists


Generated 2026-12-29 by `inst/notes/flora_coverage/flora_summary.qmd` from `export/data/curr/MYtraits.rds` (version 0.0.1, commit 2ce2630). Do not edit by hand.

MYtraits compiles plant trait data for Malaysia from two kinds of source. **Flora** data are characters transcribed from family treatments (Flora of Peninsular Malaysia, Tree Flora of Sabah and Sarawak) and taxon descriptions, so each value describes a species from herbarium specimens. **Field-measured** data come from studies that measured plants in plots, gardens or nurseries. Taxon names are aligned with taxonAlign to the World Checklist of Vascular Plants (WCVP), restricted to taxa with GBIF records in Malaysia, Brunei and Singapore; a taxon is one aligned name, which may be a species, an infraspecific taxon, or a genus or family placeholder (`Genus sp. [...]`).

## Overview

| Source         | Datasets |  Taxa | Species-rank taxa | Families | Traits |    Rows |
|:---------------|---------:|------:|------------------:|---------:|-------:|--------:|
| Flora          |       72 | 3,445 |             2,712 |       67 |    184 | 126,934 |
| Field-measured |       18 |   739 |               671 |       75 |     62 |  41,741 |
| All            |       90 | 3,789 |             3,007 |       96 |    243 | 168,675 |

Every taxon has a family match.

A further 12,184 values were read from the sources but excluded during the build and are not counted above: missing unit conversion (10,393); value out of allowable range (1,616); observation excluded in metadata (169); unsupported trait value (6).

## Flora progress

Family treatments ingested so far. A treatment is one family in one flora, so a family in both floras counts twice. 65 of 156 distinct families are ingested.

| Flora | Family treatments | Ingested | Done (%) |
|:---|---:|---:|---:|
| Flora of Peninsular Malaysia: ferns and lycophytes | 27 | 8 | 30 |
| Flora of Peninsular Malaysia: seed plants | 86 | 21 | 24 |
| Tree Flora of Sabah and Sarawak | 78 | 43 | 55 |
| All | 191 | 72 | 38 |

## Overlap between flora and field data

- **395** taxa have both flora and field-measured data (53% of field-measured taxa, 11% of flora taxa).
- **138** taxon × trait combinations have values from both sources, so flora and field values can be compared directly.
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

The 20 families with the most taxa, of 96. *Taxon × trait* counts the combinations with at least one value. *Fill* is that count as a share of taxa × traits recorded for the family.

| Family           | Taxa | Flora taxa | Field taxa | Traits | Taxon × trait |  Rows | Fill (%) |
|:-----------------|-----:|-----------:|-----------:|-------:|--------------:|------:|---------:|
| Dipterocarpaceae |  310 |        297 |         69 |    104 |          9232 | 25080 |       29 |
| Myrtaceae        |  249 |        244 |         35 |    105 |          7037 |  9436 |       27 |
| Annonaceae       |  206 |        195 |         49 |     84 |          4459 |  6988 |       26 |
| Myristicaceae    |  198 |        196 |         20 |     92 |          6126 | 11612 |       34 |
| Moraceae         |  179 |        175 |         16 |     87 |          3507 |  4742 |       23 |
| Meliaceae        |  157 |        151 |         43 |     96 |          4781 |  7326 |       32 |
| Polypodiaceae    |  145 |        145 |          0 |     39 |          2066 |  3305 |       37 |
| Sapotaceae       |  133 |        132 |         14 |    105 |          5066 |  6975 |       36 |
| Apocynaceae      |  128 |        127 |          6 |    116 |          3848 |  5696 |       26 |
| Ebenaceae        |  124 |        123 |         29 |     88 |          4426 |  8139 |       41 |
| Anacardiaceae    |  118 |        116 |         17 |     95 |          2853 |  3668 |       25 |
| Fagaceae         |  112 |        105 |         22 |     90 |          3705 |  5693 |       37 |
| Sapindaceae      |   98 |         95 |         18 |     95 |          2754 |  4334 |       30 |
| Lamiaceae        |   89 |         89 |          4 |    112 |          2368 |  3285 |       24 |
| Malvaceae        |   81 |         66 |         24 |    108 |          2127 |  3220 |       24 |
| Burseraceae      |   70 |         68 |         15 |     93 |          1783 |  2595 |       27 |
| Fabaceae         |   69 |         58 |         25 |     95 |          1849 |  3317 |       28 |
| Rutaceae         |   69 |         69 |          5 |     92 |          1573 |  2111 |       25 |
| Polygalaceae     |   63 |         61 |          7 |    107 |          2130 |  2892 |       32 |
| Elaeocarpaceae   |   59 |         58 |          5 |     91 |          2173 |  3243 |       40 |

## Traits with the most taxa

The 20 traits with the most taxa, of 243.

| Trait                          | Taxa | Flora taxa | Field taxa | Families | Datasets |
|:-------------------------------|-----:|-----------:|-----------:|---------:|---------:|
| `plant_growth_form`            | 3360 |       3360 |          0 |       67 |       72 |
| `leaf_shape`                   | 2842 |       2842 |          0 |       62 |       69 |
| `leaf_base_shape`              | 2676 |       2676 |          0 |       61 |       66 |
| `leaf_compoundness`            | 2619 |       2619 |          0 |       60 |       64 |
| `petiole_length`               | 2591 |       2591 |          0 |       59 |       66 |
| `leaf_length`                  | 2590 |       2590 |          0 |       61 |       69 |
| `leaf_apex_shape`              | 2522 |       2522 |          0 |       62 |       70 |
| `plant_height`                 | 2448 |       2385 |        106 |       70 |       65 |
| `leaf_width`                   | 2420 |       2420 |          0 |       59 |       65 |
| `inflorescence_type`           | 2161 |       2161 |          0 |       58 |       60 |
| `fruit_type`                   | 2093 |       2093 |          0 |       57 |       58 |
| `fruit_width`                  | 2007 |       2007 |          0 |       55 |       59 |
| `flower_structural_sex_type`   | 1895 |       1895 |          0 |       52 |       54 |
| `fruit_length`                 | 1775 |       1775 |          0 |       54 |       59 |
| `plant_diameter_breast_height` | 1755 |       1590 |        259 |       70 |       55 |
| `leaf_margin`                  | 1711 |       1711 |          0 |       57 |       63 |
| `flower_perianth_symmetry`     | 1671 |       1671 |          0 |       48 |       48 |
| `leaf_hairs_adult_leaves`      | 1601 |       1601 |          0 |       53 |       61 |
| `inflorescence_length`         | 1585 |       1585 |          0 |       48 |       52 |
| `leaf_phyllotaxis`             | 1584 |       1584 |          0 |       52 |       56 |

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

- **Calibration:** in the treatments already extracted, 303 of 316 field taxa matched by family and region (96%) have flora data.
- **277** field-measured taxa with no flora data fall in no FPM or TFSS treatment.

Expected and actual gain of each wave ranked in advance. Both count field taxa with no flora data from datasets outside the wave. *Expected* counts those matched to the treatment by family and region. *Actual* counts those that now have flora data from the dataset, in any region. Datasets in one wave can share taxa.

| Wave | Dataset | Treatment | Expected | Actual |
|---:|:---|:---|---:|---:|
| 4 | Ng_2002 | TFSS Ebenaceae (2002) | 13 | 21 |
| 4 | DeKok_2023 | FPM Ebenaceae (2023) | 17 | 24 |
| 4 | Mabberley_2007 | TFSS Meliaceae (2007) | 29 | 34 |
| 4 | Kochummen_1996 | TFSS Anacardiaceae (1996) | 11 | 14 |
| 4 | Wilkie_2011 | TFSS Sterculiaceae (2011) | 7 | 8 |
| 4 | Chai_2002 | TFSS Sapotaceae (2002) | 9 | 12 |
| 4 | DeWilde_2000 | TFSS Myristicaceae (2000) | 7 | 8 |
| 4 | Ashton_2011 | TFSS Myrtaceae (2011) | 24 | 29 |
| 5 | Pinard_2002 | TFSS Lecythidaceae (2002) | 5 | 6 |
| 5 | Kochummen_1995_2 | TFSS Celastraceae (1995) | 3 | 5 |
| 5 | Tipot_1995 | TFSS Olacaceae (1995) | 2 | 3 |
| 5 | Phoon_2012 | FPM Olacaceae (2012) | 2 | 3 |
| 5 | SyahidaEmiza_2013 | FPM Pandaceae (2013) | 2 | 2 |
| 5 | Tawan_2004 | TFSS Thymelaeaceae (2004) | 3 | 5 |
| 5 | Middleton_2004 | TFSS Apocynaceae (2004) | 3 | 5 |
| 5 | Prance_2012_2 | FPM Lecythidaceae (2012) | 2 | 3 |
| 5 | Chung_1995 | TFSS Cornaceae (1995) | 1 | 1 |
| 5 | DeWilde_2021 | FPM Cornaceae (2021) | 2 | 1 |
| 5 | Berhaman_1995_2 | TFSS Alangiaceae (1995) | 1 | 1 |
| 5 | Soepadmo_1996 | TFSS Ulmaceae (1996) | 2 | 3 |
| 5 | DeWilde_2007 | TFSS Polygalaceae (2007) | 3 | 4 |
| 5 | Bramley_2011 | TFSS Lamiaceae (2011) | 3 | 4 |
| 5 | Kiew_2002 | TFSS Oleaceae (2002) | 2 | 2 |
| 5 | Wong_1995 | TFSS Anisophylleaceae (1995) | 1 | 2 |
| 5 | Pereira_1996 | TFSS Crypteroniaceae (1996) | 1 | 1 |
| 5 | Wong_1995_2 | TFSS Hypericaceae (1995) | 1 | 1 |
| 5 | Bojo_1995 | TFSS Sonneratiaceae (1995) | 1 | 1 |
| 5 | Schirarend_1995 | TFSS Rhamnaceae (1995) | 1 | 1 |
| 5 | Kulip_1995 | TFSS Simaroubaceae (1995) | 1 | 2 |
| 5 | SyahidaEmiza_2013_2 | FPM Opiliaceae (2013) | 1 | 1 |
| 6 | Yii_1996 | TFSS Lythraceae (1996) | 0 | 0 |
| 6 | Latiff_1996 | TFSS Nyctaginaceae (1996) | 0 | 0 |
| 6 | Haron_1996 | TFSS Caprifoliaceae (1996) | 0 | 0 |
| 6 | Wong_1996 | TFSS Loganiaceae (1996) | 0 | 1 |
| 6 | Andrews_2002 | TFSS Aquifoliaceae (2002) | 0 | 0 |
| 6 | Chung_2002 | TFSS Proteaceae (2002) | 1 | 2 |
| 6 | Madani_1995 | TFSS Rhizophoraceae (1995) | 0 | 2 |
| 6 | Nooteboom_2013 | FPM Davalliaceae (2013) | 0 | 0 |
| 6 | Parris_2010 | FPM Polypodiaceae subfam. Grammitidoideae (2010) | 0 | 0 |
| 6 | Hovenkamp_2013 | FPM Polypodiaceae (2013) | 0 | 0 |
| 6 | Lindsay_2020 | FPM Adiantaceae (2020) | 0 | 0 |
| 6 | Beentje_2020 | FPM Aspleniaceae (2020) | 0 | 0 |
| 6 | Yao_2015 | FPM Aristolochiaceae (2015) | 0 | 0 |
| 6 | Middleton_2011 | FPM Apocynaceae Subfam. Apocynoideae (2011) | 0 | 0 |
