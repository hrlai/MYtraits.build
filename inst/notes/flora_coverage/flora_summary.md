# MYtraits coverage for taxonomists and botanists


Generated 2027-01-01 by `inst/notes/flora_coverage/flora_summary.qmd` from `export/data/curr/MYtraits.rds` (version 0.0.1, commit bc6e7b9). Do not edit by hand.

MYtraits compiles plant trait data for Malaysia from two kinds of source. **Flora** data are characters transcribed from family treatments (Flora of Peninsular Malaysia, Tree Flora of Sabah and Sarawak) and taxon descriptions, so each value describes a species from herbarium specimens. **Field-measured** data come from studies that measured plants in plots, gardens or nurseries. Taxon names are aligned with taxonAlign to the World Checklist of Vascular Plants (WCVP), restricted to taxa with GBIF records in Malaysia, Brunei and Singapore; a taxon is one aligned name, which may be a species, an infraspecific taxon, or a genus or family placeholder (`Genus sp. [...]`).

## Overview

| Source         | Datasets |  Taxa | Species-rank taxa | Families | Traits |    Rows |
|:---------------|---------:|------:|------------------:|---------:|-------:|--------:|
| Flora          |       77 | 3,740 |             2,995 |       70 |    192 | 142,511 |
| Field-measured |       18 |   739 |               671 |       75 |     62 |  41,741 |
| All            |       95 | 4,083 |             3,289 |       98 |    251 | 184,252 |

Every taxon has a family match.

A further 12,187 values were read from the sources but excluded during the build and are not counted above: missing unit conversion (10,393); value out of allowable range (1,619); observation excluded in metadata (169); unsupported trait value (6).

## Flora progress

Family treatments ingested so far. A treatment is one family in one flora, so a family in both floras counts twice. 70 of 156 distinct families are ingested.

| Flora | Family treatments | Ingested | Done (%) |
|:---|---:|---:|---:|
| Flora of Peninsular Malaysia: ferns and lycophytes | 27 | 8 | 30 |
| Flora of Peninsular Malaysia: seed plants | 86 | 26 | 30 |
| Tree Flora of Sabah and Sarawak | 78 | 43 | 55 |
| All | 191 | 77 | 40 |

## Overlap between flora and field data

- **396** taxa have both flora and field-measured data (54% of field-measured taxa, 11% of flora taxa).
- **56** taxon × trait combinations have values from both sources, so flora and field values can be compared directly.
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

The 20 families with the most taxa, of 98. *Taxon × trait* counts the combinations with at least one value. *Fill* is that count as a share of taxa × traits recorded for the family.

| Family           | Taxa | Flora taxa | Field taxa | Traits | Taxon × trait |  Rows | Fill (%) |
|:-----------------|-----:|-----------:|-----------:|-------:|--------------:|------:|---------:|
| Dipterocarpaceae |  290 |        277 |         69 |    105 |          8756 | 24077 |       29 |
| Myrtaceae        |  218 |        213 |         35 |    106 |          6111 |  8102 |       26 |
| Annonaceae       |  206 |        195 |         49 |     85 |          4463 |  6992 |       25 |
| Lamiaceae        |  185 |        185 |          4 |    141 |          6144 |  9646 |       24 |
| Moraceae         |  179 |        175 |         16 |     88 |          3507 |  4742 |       22 |
| Apocynaceae      |  173 |        173 |          6 |    127 |          5864 |  9593 |       27 |
| Myristicaceae    |  168 |        166 |         20 |     93 |          5284 |  9858 |       34 |
| Meliaceae        |  148 |        142 |         43 |     97 |          4497 |  6911 |       31 |
| Polypodiaceae    |  145 |        145 |          0 |     39 |          2066 |  3305 |       37 |
| Sapotaceae       |  131 |        130 |         14 |    106 |          4984 |  6732 |       36 |
| Ebenaceae        |  118 |        117 |         29 |     88 |          4249 |  7594 |       41 |
| Anacardiaceae    |  118 |        116 |         17 |     96 |          2857 |  3668 |       25 |
| Asteraceae       |  116 |        116 |          0 |     81 |          2807 |  3894 |       30 |
| Fagaceae         |  112 |        105 |         22 |     91 |          3707 |  5693 |       36 |
| Convolvulaceae   |  106 |        105 |          1 |    113 |          3916 |  5033 |       33 |
| Sapindaceae      |   87 |         84 |         18 |     96 |          2454 |  3819 |       29 |
| Malvaceae        |   78 |         63 |         24 |    109 |          2025 |  3080 |       24 |
| Burseraceae      |   70 |         68 |         15 |     94 |          1791 |  2595 |       27 |
| Rutaceae         |   66 |         66 |          5 |     93 |          1492 |  2012 |       24 |
| Fabaceae         |   65 |         54 |         25 |     96 |          1736 |  3151 |       28 |

## Traits with the most taxa

The 20 traits with the most taxa, of 251.

| Trait                        | Taxa | Flora taxa | Field taxa | Families | Datasets |
|:-----------------------------|-----:|-----------:|-----------:|---------:|---------:|
| `plant_growth_form`          | 3648 |       3648 |          0 |       70 |       77 |
| `leaf_shape`                 | 3039 |       3039 |          0 |       65 |       74 |
| `leaf_base_shape`            | 2864 |       2864 |          0 |       64 |       71 |
| `leaf_length`                | 2776 |       2776 |          0 |       64 |       74 |
| `petiole_length`             | 2750 |       2750 |          0 |       62 |       71 |
| `leaf_apex_shape`            | 2706 |       2706 |          0 |       65 |       75 |
| `leaf_compoundness`          | 2683 |       2683 |          0 |       63 |       68 |
| `leaf_width`                 | 2622 |       2622 |          0 |       62 |       70 |
| `inflorescence_type`         | 2497 |       2497 |          0 |       61 |       65 |
| `plant_height`               | 2474 |       2411 |        106 |       72 |       69 |
| `fruit_type`                 | 2412 |       2412 |          0 |       60 |       63 |
| `fruit_width`                | 2084 |       2084 |          0 |       58 |       64 |
| `flower_structural_sex_type` | 1999 |       1999 |          0 |       54 |       57 |
| `fruit_length`               | 1932 |       1932 |          0 |       57 |       64 |
| `leaf_margin`                | 1927 |       1927 |          0 |       60 |       68 |
| `leaf_hairs_adult_leaves`    | 1827 |       1827 |          0 |       56 |       66 |
| `leaf_phyllotaxis`           | 1763 |       1763 |          0 |       55 |       61 |
| `inflorescence_length`       | 1661 |       1661 |          0 |       51 |       57 |
| `flower_perianth_symmetry`   | 1626 |       1626 |          0 |       49 |       51 |
| `flower_ovary_position`      | 1623 |       1623 |          0 |       52 |       55 |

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

- **Calibration:** in the treatments already extracted, 305 of 318 field taxa matched by family and region (96%) have flora data.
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
| 5 | Middleton_2004 | TFSS Apocynaceae (2004) | 1 | 2 |
| 5 | Prance_2012_2 | FPM Lecythidaceae (2012) | 2 | 3 |
| 5 | Chung_1995 | TFSS Cornaceae (1995) | 1 | 1 |
| 5 | DeWilde_2021 | FPM Cornaceae (2021) | 2 | 1 |
| 5 | Berhaman_1995_2 | TFSS Alangiaceae (1995) | 1 | 1 |
| 5 | Soepadmo_1996 | TFSS Ulmaceae (1996) | 2 | 3 |
| 5 | DeWilde_2007 | TFSS Polygalaceae (2007) | 3 | 4 |
| 5 | Bramley_2011 | TFSS Lamiaceae (2011) | 0 | 0 |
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
