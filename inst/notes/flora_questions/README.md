# Flora questions for taxonomists and botanists

This folder collects the open questions that flora extraction leaves in each
flora dataset's `metadata.yml` (`questions:`). It groups them into themes and
ranks them. `questions.qmd` renders the same content twice: as a page on
GitHub, `questions.md`, which keeps the record, and as a Word file,
`questions.docx`, which we email to taxonomists and botanists. It is the
companion of the coverage report (`inst/notes/flora_coverage/`): that one
shows what the database holds, this one asks what we could not decide.

Questions that need a new trait or level go to the AusTraits Plant Dictionary
through `inst/notes/upstream_traits/`; the page lists them only for
completeness.

## For reviewers

Most reviewers do not use GitHub, so they work in Word only:

1. We email every reviewer the same `questions.docx`. It opens with a
   thank-you, the MYtraits logo and the maintainer's contact.
2. Its "Where to start" note sends the reviewer to "Questions for
   taxonomists and botanists", ranked most important first. The trait
   vocabulary and MYtraits team lists after it need no reply and have one
   comment box each.
3. Each item shows its theme's question in bold. Every item's questions, even a
   single one, follow under "The N questions this item covers", a heading
   that starts collapsed (Word 2013 or later); the reviewer opens it with
   the triangle beside it.
   Then comes a "Your answer" heading and a shaded box. Yes, no or "not
   sure" is an answer; an empty box skips the item. A reviewer may also
   propose a trait the database lacks.
4. A "Terms we use" list at the start of the section defines our words
   (trait, level, row, copy down, qualifier and so on). Add to it when a
   new ask uses another.
5. The reviewer adds their name and email in the boxes at the top, saves
   the file with their name in the file name, and emails it back.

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
| `questions.md` | Quarto | Committed: the record on GitHub. |
| `questions.docx` | Quarto | The same content with answer boxes, git-ignored: sent by email. |
| `README.md` | hand | This file. |

Never edit `questions.md` by hand. Quarto overwrites it.

## Render

Run from the project root. Quarto comes with Positron and RStudio; cloud
agents get it from `.github/agent-setup.sh`.

```bash
quarto render inst/notes/flora_questions/questions.qmd
```

This writes `questions.md` and `questions.docx` next to the `.qmd`. Add
`--to gfm` to write only `questions.md`. The two differ only where the
formats do: the Word file has the name, email and answer boxes, and folds
each item's questions under collapsed headings where GitHub uses
collapsed blocks. Each Word answer box sits under its own Heading 4, which
ends the fold above it.

Inputs:

- `data/*/metadata.yml` of flora datasets (`basis_of_record:
  preserved_specimen`): the `questions:` blocks.
- `data/*/raw/trait_data.csv`: rows whose `notes` cite a question, and the
  families in each dataset.
- `.github/skills/extract-traits-from-floras-my/SKILL.md` and its
  `references/scoring_rules.md`: rules that cite a question.
- `themes.csv` and `decisions.csv`.

The render stops on a typo in the hand files: a question that no longer
exists, an unknown theme, audience or status, an answered row without an
answer, a `taxonomist` question without a theme, or a question whose audience
differs from its theme's. The render
log shows the counts, the asks by audience and tier, then stub rows for
questions not yet in `decisions.csv`.

## The hand files

`themes.csv`:

- `theme`: stable `lower_snake_case` key. Reviewers reply by it, so do not
  rename a theme once sent.
- `audience`: as below. Every question in a theme shares it.
- `ask`: one plain question a botanist can answer without reading our code.

`decisions.csv`, one row per question (`dataset_id`, `question` as the key in
`metadata.yml`, e.g. `question3`):

- `theme`: required for `taxonomist` questions, even when the question
  shares its decision with no other, so that every reviewer item opens with
  a plain ask. May be blank for `apd` and `dataset_curator` questions.
- `audience`:
  - `taxonomist`: how to read the botany, the flora's wording or the
    printed source (misprints, headings, page or voucher citations, taxon
    identity); the printed-source ones also go with the source-file request
    (#91);
  - `apd`: needs a new trait or level;
  - `dataset_curator`: our own scope or format choice, as the dataset
    curators of traits.build metadata; listed, no reply needed.
- `status`: `open`, `sent` (needs `sent_date`), `answered` (needs `answer`)
  or `withdrawn`.
- `answer`, `answered_by`, `answer_date` (YYYY-MM-DD), `notes`.

## Ranking

An *ask* is a theme, or an `apd` or `dataset_curator` question with no
theme. Open and sent asks are
ranked in tiers, then by rows affected:

1. A skill rule cites one of its questions (`SKILL.md` or
   `references/scoring_rules.md`, usually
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

Reviewers see only the rank order, not the tiers.

## Update cycle

Run this after each wave of flora datasets has merged, or when answers come
back, on a branch from `origin/main`. Do not run it on a family branch:
parallel branches would conflict on the generated files.

1. Render `questions.md`.
2. Paste the stub rows from the render log into `decisions.csv`. Give each an
   audience. Give each `taxonomist` question a theme: an existing one when it
   repeats that decision, or a new row in `themes.csv` with a short ask,
   even for a single question.
3. Render again. Fix any error it stops on.
4. Commit the folder (`questions.docx` stays untracked) and open a PR.
5. After the merge, render `questions.docx` from `main` and email it to
   every reviewer. Set `status = sent` and `sent_date` on what you sent.
6. When a Word file comes back, save it outside the repository and ask an agent
   to ingest it. The agent reads it with `quarto pandoc <file>.docx -t gfm`,
   where each answer box follows a "Your answer to `<ID>`" heading; comment
   boxes under the no-reply lists name their own IDs. A theme's answer goes to
   every question in that theme. For each answered question it sets
   `status = answered`, `answer`, `answered_by` (the name at the top) and
   `answer_date` (the day it came back) in `decisions.csv`, and leaves empty
   boxes open. When several reviewers answer the same item, it keeps every
   answer, each prefixed with its reviewer's name, and lists all names in
   `answered_by`. The reviewer's email is for following up only: never commit
   it.
7. Act on the answers: change the skill rule (drop its `provisional` marker
   or rewrite it), and rebuild the affected datasets as the skill describes.
   Keep the question in `metadata.yml`; it is the record of what was asked.
   Render again: the answered question drops off the page.

Related: the accuracy audit of extracted values (#151) goes to the same
reviewers; its review sheet is a guide, and the same Word format can serve
it.
