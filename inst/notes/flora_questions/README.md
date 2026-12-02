# Flora questions for botanists and flora editors

This folder collects the open questions that flora extraction leaves in each
flora dataset's `metadata.yml` (`questions:`). It groups them into themes and
ranks them. `questions.qmd` renders them twice: as a page on GitHub,
`questions.md`, which keeps the record, and as one Word file per reviewer
audience, which we email to taxonomists, botanists and flora editors. It is
the companion of the coverage report (`inst/notes/flora_coverage/`): that one
shows what the database holds, this one asks what we could not decide.

Questions that need a new trait or level go to the AusTraits Plant Dictionary
through `inst/notes/upstream_traits/`; the page lists them only for
completeness.

## For reviewers

Most reviewers do not use GitHub, so they work in Word only:

1. We email each reviewer the Word file for their audience:
   `questions_taxonomist.docx` (how to read the botany) or
   `questions_flora_editor.docx` (the printed source).
2. The reviewer starts at Tier 1 and types a sentence or two in the shaded
   box under each item. "Not sure" is an answer; an empty box skips the item.
3. The reviewer adds their name in the box at the top, saves the file with
   their name in the file name, and emails it back.

Reviewers edit only the answer boxes. They need no GitHub account and never
see `themes.csv`, `decisions.csv` or `metadata.yml`. Anyone who prefers
GitHub can read `questions.md` and reply by email with the item's ID (a theme
such as `compound_fruit_size`, or a question such as `Kochummen_2000 q2`).

## Files

| File | Edited by | Purpose |
|---|---|---|
| `themes.csv` | hand | One row per theme: `audience` and one general `ask`. |
| `decisions.csv` | hand | One row per question: theme, audience, status, answer. |
| `questions.qmd` | hand (rarely) | Reads the questions and citations, joins the two files, ranks, renders the outputs. |
| `questions.md` | Quarto | Every audience, committed: the record on GitHub. |
| `questions_<audience>.docx` | Quarto | One audience with answer boxes, git-ignored: sent by email. |
| `README.md` | hand | This file. |

Never edit `questions.md` by hand. Quarto overwrites it.

## Render

Run from the project root. Quarto comes with Positron and RStudio; cloud
agents get it from `.github/agent-setup.sh`.

```bash
quarto render inst/notes/flora_questions/questions.qmd --to gfm
quarto render inst/notes/flora_questions/questions.qmd --to docx \
  -P audience:taxonomist -M output-file:questions_taxonomist.docx
quarto render inst/notes/flora_questions/questions.qmd --to docx \
  -P audience:flora_editor -M output-file:questions_flora_editor.docx
```

The first command writes `questions.md`. The other two write the Word files
next to it; `-M output-file` keeps them there, where `--output` would put
them in the project root. The Word files carry no section for the trait
vocabulary, the MYtraits team or answered questions, since those need no
reply.

Inputs:

- `data/*/metadata.yml` of flora datasets (`basis_of_record:
  preserved_specimen`): the `questions:` blocks.
- `data/*/raw/trait_data.csv`: rows whose `notes` cite a question, and the
  families in each dataset.
- `.github/skills/extract-traits-from-floras-my/SKILL.md`: rules that cite a
  question.
- `themes.csv` and `decisions.csv`.

The render stops on a typo in the hand files: a question that no longer
exists, an unknown theme, audience or status, an answered row without an
answer, or a question whose audience differs from its theme's. The render
log shows the counts, then stub rows for questions not yet in
`decisions.csv`.

## The hand files

`themes.csv`:

- `theme`: stable `lower_snake_case` key. Reviewers reply by it, so do not
  rename a theme once sent.
- `audience`: as below. Every question in a theme shares it.
- `ask`: one plain question a botanist can answer without reading our code.

`decisions.csv`, one row per question (`dataset_id`, `question` as the key in
`metadata.yml`, e.g. `question3`):

- `theme`: blank when the question shares its decision with no other.
- `audience`:
  - `taxonomist`: how to read the botany or the flora's wording;
  - `flora_editor`: the printed source (misprints, headings, page or voucher
    citations, taxon identity); these also go with the source-file request
    (#91);
  - `apd`: needs a new trait or level;
  - `dataset_curator`: our own scope or format choice, as the dataset
    curators of traits.build metadata; listed, no reply needed.
- `status`: `open`, `sent` (needs `sent_date`), `answered` (needs `answer`)
  or `withdrawn`.
- `answer`, `answered_by`, `answer_date` (YYYY-MM-DD), `notes`.

## Ranking

An *ask* is a theme, or a question with no theme. Open and sent asks are
ranked in tiers, then by rows affected:

1. A skill rule cites one of its questions (`SKILL.md`, usually
   `provisional (<ID> question N)`): the answer changes how every later
   flora is scored.
2. It spans two or more floras: its questions come from several datasets,
   or rows in other datasets cite it.
3. One flora, 10 or more rows affected.
4. The rest.

*Rows affected* is the larger of the trait rows whose `notes` cite the
question and the row count the question text states ("(59 rows)"). A note
citing several questions at once ("questions 1--5") counts for none, since
it cannot say which one it depends on. Floras that do not cite questions in
row notes count only what the text states, so treat the number as a lower
bound.

## Update cycle

Run this after each wave of flora datasets has merged, or when answers come
back, on a branch from `origin/main`. Do not run it on a family branch:
parallel branches would conflict on the generated files.

1. Render `questions.md`.
2. Paste the stub rows from the render log into `decisions.csv`. Give each an
   audience, and a theme when it repeats an existing one (or add a theme to
   `themes.csv` when two or more questions share a new decision).
3. Render again. Fix any error it stops on.
4. Commit the folder (the `.docx` files stay untracked) and open a PR.
5. After the merge, render the two Word files from `main` and email each
   reviewer the one for their audience. Set `status = sent` and `sent_date`
   on what you sent.
6. When a Word file comes back, save it outside the repository and ask an
   agent to ingest it. The agent reads it with
   `quarto pandoc <file>.docx -t gfm`, where each answer box follows its
   item's ID heading. A theme's answer goes to every question in that theme.
   For each answered question it sets `status = answered`, `answer`,
   `answered_by` (the name at the top) and `answer_date` (the day it came
   back) in `decisions.csv`, and leaves empty boxes open.
7. Act on the answers: change the skill rule (drop its `provisional` marker
   or rewrite it), and rebuild the affected datasets as the skill describes.
   Keep the question in `metadata.yml`; it is the record of what was asked.
   Render again so `questions.md` moves the question to "Answered".

Related: the accuracy audit of extracted values (#151) goes to the same
reviewers; its review sheet is a guide, and the same Word format can serve
it.
