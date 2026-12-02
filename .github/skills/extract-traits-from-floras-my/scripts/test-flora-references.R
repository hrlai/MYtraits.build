source(
  ".github/skills/extract-traits-from-floras-my/scripts/flora_references.R"
)

# Lines as pdftools gives them after a "References" heading.
lines <- c(
  "Chua, L.S.L. 2010. Species assessment and conservation in Peninsular Malaysia. In: R.",
  "Kiew, R.C.K. Chung, L.G. Saw, E. Soepadmo & P.C. Boyce (eds.). Flora of Peninsular",
  "Malaysia 2, 1: 47-54.",
  "201",
  "BIOGEOGRAPHY AND ECOLOGY (ASHTON)",
  "Ranker, T.A., Smith, A.R., Parris, B.S., Geiger, J.M.O., Haufler, C.H., Straub, S.C.K. &",
  "Schneider, H. 2004. Phylogeny and evolution of grammitid ferns. Taxon 53: 415-428.",
  "Ashton, P.S. 1995. Biogeography and ecology. Pp.",
  "XLIII-LI.",
  "Anderson, J.A.R. 1963. The flora of the peat swamp forests of Sarawak and Brunei,",
  "including a catalogue. Gard. Bull. Sing. 20: 131-228.",
  "Ding Hou. 1958. Rhizophoraceae. Flora Malesiana 1, 5(4): 429-493.",
  "Anon. (undated). Global Strategy for Plant Conservation.",
  "Stone, B.C. 1980 The vegetation of Pulau Balambangan, Sabah.",
  "Appendix 1. Summary of the five criteria."
)
r <- .flora_ref_split(lines, seq_along(lines))
stopifnot(
  identical(
    r$key,
    c(
      "Chua_2010",
      "Ranker_2004",
      "Ashton_1995",
      "Anderson_1963",
      "DingHou_1958",
      "Anon_undated",
      "Stone_1980"
    )
  ),
  str_detect(r$citation[1], "Flora of Peninsular Malaysia 2, 1: 47-54\\.$"),
  str_detect(r$citation[3], "Pp\\. XLIII-LI\\.$"),
  !any(str_detect(r$citation, "ASHTON|Appendix")),
  r$pdf_page[2] == 6
)
message("test-flora-references: ok")
