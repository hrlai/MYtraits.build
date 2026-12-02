# Flora questions for botanists and flora editors

This folder collects the open questions that flora extraction leaves in each
flora dataset's `metadata.yml` (`questions:`). It groups them into themes,
ranks them, and writes a page, `questions.md`, that we send to taxonomists,
botanists and flora editors. It is the companion of the coverage report
(`inst/notes/flora_coverage/`): that one shows what the database holds, this
one asks what we could not decide.

Questions that need a new trait or level go to the AusTraits Plant Dictionary
through `inst/notes/upstream_traits/`; this page lists them only for
completeness.

## For reviewers

A reviewer (taxonomist, botanist or flora editor) needs one file:
`questions.md`, opened from the permalink we send. The repository is public,
so GitHub shows the page without an account.

- Read the section for your audience. Start at Tier 1; each item names the
  ID to reply by and opens to show the questions it groups.
- Reply to whoever sent the link, by email or any other channel. Give the ID
  (a theme such as `compound_fruit_size`, or a question such as
  `Kochummen_2000 q2`) and your view in a sentence. "Not sure" is an answer.
- `questions.csv` holds the same questions as a table, for reviewers who
  prefer a spreadsheet. It is optional.

Reviewers do not edit any file, need no GitHub account and never see
`themes.csv`, `decisions.csv` or `metadata.yml`. The dataset curators copy
each answer into `decisions.csv` (see [Update cycle](#update-cycle)).

## Files

| File | Edited by | Purpose |
|---|---|---|
| `themes.csv` | hand | One row per theme: `audience` and one general `ask`. |
| `decisions.csv` | hand | One row per question: theme, audience, status, answer. |
| `make_report.R` | hand (rarely) | Reads the questions and citations, joins the two files, ranks, writes the outputs. |
| `questions.md` | script | The page sent to reviewers. |
| `questions.csv` | script | Every question with theme, tier, counts and status, for filtering in R. |
| `README.md` | hand | This file. |

Never edit `questions.md` or `questions.csv` by hand. The script overwrites
them.

## Regenerate

Run from the project root:

```bash
uvr run inst/notes/flora_questions/make_report.R
```

Inputs:

- `data/*/metadata.yml` of flora datasets (`basis_of_record:
  preserved_specimen`): the `questions:` blocks.
- `data/*/raw/trait_data.csv`: rows whose `notes` cite a question, and the
  families in each dataset.
- `.github/skills/extract-traits-from-floras-my/SKILL.md`: rules that cite a
  question.
- `themes.csv` and `decisions.csv`.

The script stops on a typo in the hand files: a question that no longer
exists, an unknown theme, audience or status, an answered row without an
answer, or a question whose audience differs from its theme's. It prints
counts by audience and tier, then stub rows for questions not yet in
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

1. Run the script.
2. Paste the stub rows it prints into `decisions.csv`. Give each an audience,
   and a theme when it repeats an existing one (or add a theme to
   `themes.csv` when two or more questions share a new decision).
3. Run the script again. Fix any error it stops on.
4. Commit the whole folder together and open a PR.
5. After the merge, send reviewers a permalink to `questions.md` (press `y`
   on the GitHub file page). Set `status = sent` and `sent_date` on what you
   sent.
6. When an answer comes back: set `status = answered` with the answer, change
   the skill rule (drop its `provisional` marker or rewrite it), and rebuild
   the affected datasets as the skill describes. Keep the question in
   `metadata.yml`; it is the record of what was asked.

Related: the accuracy audit of extracted values (#151) goes to the same
reviewers but uses its own review sheet.
