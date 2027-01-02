# MYtraits coverage for taxonomists and botanists


Generated 2027-01-02 by `inst/notes/flora_coverage/flora_summary.qmd` from `export/data/curr/MYtraits.rds` (version 0.0.1, commit c1513a1). Do not edit by hand.

MYtraits compiles plant trait data for Malaysia from two kinds of source. **Flora** data are characters transcribed from family treatments (Flora of Peninsular Malaysia, Tree Flora of Sabah and Sarawak) and taxon descriptions, so each value describes a species from herbarium specimens. **Field-measured** data come from studies that measured plants in plots, gardens or nurseries. Taxon names are aligned with taxonAlign to the World Checklist of Vascular Plants (WCVP), restricted to taxa with GBIF records in Malaysia, Brunei and Singapore; a taxon is one aligned name, which may be a species, an infraspecific taxon, or a genus or family placeholder (`Genus sp. [...]`).

## Overview

| Source         | Datasets |  Taxa | Species-rank taxa | Families | Traits |    Rows |
|:---------------|---------:|------:|------------------:|---------:|-------:|--------:|
| Flora          |      112 | 3,974 |             3,123 |      102 |    202 | 151,375 |
| Field-measured |       18 |   739 |               671 |       75 |     62 |  41,741 |
| All            |      130 | 4,313 |             3,413 |      125 |    261 | 193,116 |

Every taxon has a family match.

A further 12,188 values were read from the sources but excluded during the build and are not counted above: missing unit conversion (10,393); value out of allowable range (1,620); observation excluded in metadata (169); unsupported trait value (6).

## Flora progress

Family treatments ingested so far. A treatment is one family in one flora, so a family in both floras counts twice. 102 of 156 distinct families are ingested.

| Flora | Family treatments | Ingested | Done (%) |
|:---|---:|---:|---:|
| Flora of Peninsular Malaysia: ferns and lycophytes | 27 | 8 | 30 |
| Flora of Peninsular Malaysia: seed plants | 86 | 26 | 30 |
| Tree Flora of Sabah and Sarawak | 78 | 78 | 100 |
| All | 191 | 112 | 59 |

## Overlap between flora and field data

- **400** taxa have both flora and field-measured data (54% of field-measured taxa, 10% of flora taxa).
- **55** taxon × trait combinations have values from both sources, so flora and field values can be compared directly.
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

The 20 families with the most taxa, of 125. *Taxon × trait* counts the combinations with at least one value. *Fill* is that count as a share of taxa × traits recorded for the family.

| Family           | Taxa | Flora taxa | Field taxa | Traits | Taxon × trait |  Rows | Fill (%) |
|:-----------------|-----:|-----------:|-----------:|-------:|--------------:|------:|---------:|
| Dipterocarpaceae |  290 |        277 |         69 |    105 |          8610 | 23935 |       28 |
| Myrtaceae        |  218 |        213 |         35 |    106 |          6266 |  8259 |       27 |
| Annonaceae       |  206 |        195 |         49 |     85 |          4463 |  6992 |       25 |
| Lamiaceae        |  185 |        185 |          4 |    141 |          6144 |  9646 |       24 |
| Moraceae         |  179 |        175 |         16 |     88 |          3507 |  4742 |       22 |
| Apocynaceae      |  173 |        173 |          6 |    127 |          5873 |  9604 |       27 |
| Myristicaceae    |  168 |        166 |         20 |     93 |          5278 |  9852 |       34 |
| Meliaceae        |  148 |        142 |         43 |     97 |          4551 |  6970 |       32 |
| Polypodiaceae    |  145 |        145 |          0 |     39 |          2066 |  3305 |       37 |
| Sapotaceae       |  131 |        130 |         14 |    106 |          4985 |  6734 |       36 |
| Ebenaceae        |  118 |        117 |         29 |     88 |          4216 |  7559 |       41 |
| Anacardiaceae    |  118 |        116 |         17 |     96 |          2850 |  3662 |       25 |
| Asteraceae       |  116 |        116 |          0 |     81 |          2807 |  3894 |       30 |
| Fagaceae         |  112 |        105 |         22 |     91 |          3688 |  5674 |       36 |
| Convolvulaceae   |  106 |        105 |          1 |    113 |          3916 |  5033 |       33 |
| Malvaceae        |   93 |         78 |         24 |    140 |          2352 |  3463 |       18 |
| Sapindaceae      |   90 |         87 |         18 |    117 |          2497 |  3875 |       24 |
| Burseraceae      |   70 |         68 |         15 |     94 |          1848 |  2653 |       28 |
| Rutaceae         |   66 |         66 |          5 |     93 |          1493 |  2013 |       24 |
| Fabaceae         |   65 |         54 |         25 |     96 |          1732 |  3143 |       28 |

## Traits with the most taxa

The 20 traits with the most taxa, of 261.

| Trait                        | Taxa | Flora taxa | Field taxa | Families | Datasets |
|:-----------------------------|-----:|-----------:|-----------:|---------:|---------:|
| `plant_growth_form`          | 3879 |       3879 |          0 |      102 |      112 |
| `leaf_shape`                 | 3161 |       3161 |          0 |       95 |      109 |
| `leaf_base_shape`            | 2975 |       2975 |          0 |       92 |      103 |
| `leaf_length`                | 2869 |       2869 |          0 |       91 |      105 |
| `petiole_length`             | 2858 |       2858 |          0 |       90 |      104 |
| `leaf_compoundness`          | 2855 |       2855 |          0 |       94 |      103 |
| `leaf_apex_shape`            | 2808 |       2808 |          0 |       94 |      108 |
| `leaf_width`                 | 2707 |       2707 |          0 |       87 |       99 |
| `inflorescence_type`         | 2675 |       2675 |          0 |       92 |       99 |
| `plant_height`               | 2589 |       2526 |        106 |      100 |      103 |
| `fruit_type`                 | 2550 |       2550 |          0 |       90 |       97 |
| `fruit_width`                | 2179 |       2179 |          0 |       85 |       95 |
| `flower_structural_sex_type` | 2141 |       2141 |          0 |       82 |       89 |
| `leaf_margin`                | 2068 |       2068 |          0 |       87 |      100 |
| `fruit_length`               | 2014 |       2014 |          0 |       82 |       93 |
| `leaf_hairs_adult_leaves`    | 1932 |       1932 |          0 |       79 |       93 |
| `leaf_phyllotaxis`           | 1846 |       1846 |          0 |       76 |       84 |
| `inflorescence_length`       | 1738 |       1738 |          0 |       73 |       81 |
| `flower_ovary_position`      | 1715 |       1715 |          0 |       81 |       85 |
| `flower_perianth_symmetry`   | 1706 |       1706 |          0 |       69 |       75 |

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

| Treatment            | Pages | Text layer   | Expected gain | Gain per 100 pp |
|:---------------------|------:|:-------------|--------------:|----------------:|
| FPM Meliaceae (2013) |   244 | born_digital |             4 |             1.6 |

- **Calibration:** in the treatments already extracted, 307 of 320 field taxa matched by family and region (96%) have flora data.
- **275** field-measured taxa with no flora data fall in no FPM or TFSS treatment.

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
| 5 | SyahidaEmiza_2013_2 | FPM Opiliaceae (2013) | 0 | 0 |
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
