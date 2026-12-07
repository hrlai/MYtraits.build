# Flora skill learning curve, for maintainers


Generated 2026-12-07 by `inst/notes/flora_coverage/skill_summary.qmd` from the git history at commit 4f5e8d9 and `export/data/curr/MYtraits.rds`. Do not edit by hand.

The `extract-traits-from-floras-my` skill (`SKILL.md`, the shared `scripts/flora_*.R`, and `assets/`) is revised as each flora family exposes a gap. This report measures how much it changed per family, to see whether the skill is levelling off.

## Method

- **Family**: the merge to `main` that added a flora dataset’s `raw/build_trait_data.R`, dated by that merge. One merge may add more than one dataset. The 8 datasets of the bootstrap merge (#94: Adema_1996, Berhaman_1995, Coode_2018, Hughes_2013, Kochummen_1995, Lim_2010, NorEzzawanis_2010, Yao_2010) arrived with the skill and are left out; the skill then had 5,619 words and 2,008 script lines.
- **Window**: family *k*’s window is every merge after family *k*−1’s, up to and including family *k*’s. Changes are split into **in PR** (family *k*’s own merge) and **between** (the other merges in the window: skill follow-ups and fixes). The learning curve uses their sum.
- **Measures**, summed over each merge’s diff against its first parent: words added and removed in `SKILL.md` (word churn, because rumdl rewraps lines at 80 columns); lines added and removed in the shared scripts (excluding tests), the tests and the other assets; dictionary rows added and removed; lines changed in other datasets’ existing `data.csv` (regression churn); `provisional` markers added and removed in `SKILL.md`.
- Taxa per family are from the built database.

## Per family

Churn cells show *in PR / between*.

| \# | Merged | PR | Datasets | Taxa | SKILL.md words | Script lines | Test lines | Dictionary +/− | Other assets | Regression lines | Provisional +/− | Between PRs |
|---:|:---|:---|:---|---:|---:|---:|---:|---:|---:|---:|---:|:---|
| 1 | 2026-10-29 | \#108 | NorEzzawanis_2010_2 | 3 | 0 / 544 | 0 / 82 | 0 / 34 | +0 / −0 | 4 | 0 | +0 / −0 | 97, 110 |
| 2 | 2026-10-29 | \#95 | CampbellGasis_1996 | 2 | 65 / 0 | 2 / 0 | 0 / 0 | +0 / −0 | 0 | 0 | +0 / −0 |  |
| 3 | 2026-10-29 | \#96 | Pungga_1996 | 8 | 173 / 0 | 6 / 0 | 0 / 0 | +0 / −0 | 7 | 0 | +0 / −0 |  |
| 4 | 2026-10-29 | \#109 | Kiew_2015 | 8 | 369 / 0 | 16 / 0 | 0 / 0 | +0 / −0 | 0 | 0 | +0 / −0 |  |
| 5 | 2026-10-29 | \#111 | Jutta_2012 | 5 | 198 / 0 | 57 / 0 | 10 / 0 | +0 / −0 | 4 | 17 | +0 / −0 |  |
| 6 | 2026-10-30 | \#115 | Wong_2010 | 36 | 153 / 467 | 18 / 95 | 0 / 43 | +0 / −0 | 15 | 0 | +2 / −0 | 112, 113, 114 |
| 7 | 2026-10-30 | \#118 | Cheek_2012 | 11 | 277 / 0 | 0 / 0 | 0 / 0 | +0 / −0 | 8 | 0 | +3 / −0 | 116, 117 |
| 8 | 2026-10-31 | \#126 | Ashton_2004, Kochummen_2000, Soepadmo_2000 | 573 | 263 / 812 | 0 / 75 | 0 / 15 | +0 / −0 | 8 | 304 | +2 / −0 | 119, 122, 123, 124, 125 |
| 9 | 2026-11-02 | \#135 | Prance_1995 | 22 | 129 / 213 | 0 / 288 | 0 / 31 | +0 / −0 | 12 | 52 | +0 / −0 | 131, 132, 130, 134, 133 |
| 10 | 2026-11-02 | \#137 | Beentje_2023 | 54 | 399 / 0 | 0 / 0 | 0 / 0 | +0 / −0 | 6 | 0 | +3 / −0 |  |
| 11 | 2026-11-02 | \#136 | Prance_2012 | 25 | 164 / 0 | 1 / 0 | 0 / 0 | +0 / −0 | 18 | 0 | +0 / −0 |  |
| 12 | 2026-11-02 | \#142 | Kiew_2010 | 10 | 252 / 0 | 27 / 0 | 15 / 0 | +0 / −0 | 0 | 0 | +1 / −2 |  |
| 13 | 2026-11-02 | \#143 | Jaman_2020 | 22 | 204 / 0 | 11 / 0 | 0 / 0 | +0 / −0 | 4 | 0 | +1 / −1 |  |
| 14 | 2026-11-03 | \#153 | Jones_1995 | 68 | 41 / 299 | 0 / 21 | 0 / 39 | +0 / −0 | 37 | 75 | +0 / −3 | 146, 147 |
| 15 | 2026-11-03 | \#176 | DeWilde_2000, DeWilde_2018 | 239 | 300 / 959 | 0 / 225 | 0 / 111 | +340 / −0 | 358 | 47 | +1 / −0 | 154, 155, 156, 158, 159, 161, 168, 169, 170, 172, 173, 175 |
| 16 | 2026-11-04 | \#182 | Turner_2014 | 195 | 244 / 85 | 0 / 61 | 0 / 63 | +0 / −0 | 0 | 141 | +2 / −0 | 179, 180, 181 |
| 17 | 2026-11-06 | \#187 | Hou_2000 | 58 | 179 / 546 | 13 / 115 | 0 / 11 | +9 / −0 | 0 | 2,512 | +0 / −0 | 184, 186 |
| 18 | 2026-11-06 | \#189 | Nooteboom_2010 | 34 | 381 / 0 | 0 / 0 | 0 / 0 | +2 / −0 | 0 | 0 | +0 / −0 |  |
| 19 | 2026-12-03 | \#223 | Ng_2002 | 86 | 174 / 1,296 | 0 / 503 | 0 / 480 | +30 / −4 | 272 | 206 | +3 / −0 | 191, 192, 193, 196, 199, 198, 200, 202, 204, 203, 206, 205, 194, 218, 219, 224, 225, 221, 226, 227 |
| 20 | 2026-12-04 | \#231 | DeKok_2023 | 72 | 417 / 80 | 0 / 61 | 0 / 33 | +1 / −1 | 0 | 0 | +3 / −0 | 228 |
| 21 | 2026-12-04 | \#230 | Kochummen_1996 | 116 | 82 / 0 | 47 / 0 | 10 / 0 | +1 / −0 | 0 | 0 | +0 / −0 |  |
| 22 | 2026-12-04 | \#232 | Mabberley_2007 | 151 | 196 / 0 | 0 / 0 | 0 / 0 | +1 / −0 | 0 | 0 | +1 / −0 |  |
| 23 | 2026-12-06 | \#253 | Wilkie_2011 | 66 | 169 / 323 | 12 / 304 | 8 / 220 | +7 / −3 | 0 | 115 | +1 / −0 | 237, 238, 239, 241, 242, 245, 254 |
| 24 | 2026-12-07 | \#256 | Ashton_2011, Chai_2002 | 376 | 171 / 167 | 4 / 28 | 6 / 9 | +7 / −0 | 0 | 34 | +0 / −0 | 255 |

Not yet attributed (merges since the latest family, in the next family’s window): PRs 257, 258, 259, 260, 264; 597 SKILL.md words, 232 script lines.

## Churn per family

Bars are families in merge order; the line is the rolling median of the last 5 families. Large families expose more cases, so churn is also shown per 100 taxa.

![](skill_summary_files/figure-commonmark/unnamed-chunk-3-1.svg)

## Cumulative skill size

![](skill_summary_files/figure-commonmark/unnamed-chunk-4-1.svg)

## Is it levelling off?

Over 24 families, comparing the first 5 with the last 5:

- Median `SKILL.md` churn per family: 198 words, then 338.
- Median shared-script churn per family: 16 lines, then 47.
- 1 of the last 5 families needed no shared-script change (in PR or between).
- `SKILL.md` grew by 1,285 words over the first 5 families and by 1,439 words over the last 5; it now has 15,372 words and the shared scripts 3,446 lines.

These are descriptive. Churn also depends on how unusual a family’s treatment is, and on changes made for reasons other than the family (a refactor between families counts towards the next one).
