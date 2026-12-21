# Value audit

A Shiny app to check flora-extracted trait values against the source PDF, one
`data.csv` row at a time. It is a prototype for one reviewer with a local clone
and the flora PDFs (#151). It is not yet a tool for outside reviewers.

## Run it

1. Install packages (once, or after `uvr.lock` changes): `uvr sync`.

2. Download the PDF of the treatment to review, if you do not have it yet
   (`flora_fetch()`, see the flora skill). PDFs live in
   `inst/extdata/myflora/pdf/FPM/` and `.../TFSS/`. The app lists the PDFs in
   that folder and serves them from disk: nothing is uploaded or copied.

3. From the repository root, start the app in a terminal:

   ```bash
   uvr run inst/notes/value_audit/run.R
   ```

   Or from the R console of an IDE (Positron, RStudio). Open the repository as
   the project or workspace, so that the working directory is the root and
   `.Rprofile` links the uvr library. Then run:

   ```r
   source("inst/notes/value_audit/run.R")
   ```

   This is the same as
   `shiny::runApp("inst/notes/value_audit", port = 8765, launch.browser = FALSE)`.
   Do not use the IDE's *Run App* button: it opens the app in the IDE's viewer,
   which has no Firefox PDF viewer.

4. Open <http://127.0.0.1:8765> in **Firefox**. Its built-in PDF viewer reads
   the `#page=` and `#search=` parts of the address, which the app uses.
   Other browsers are untested.

5. Stop the app with `Ctrl+C` in the terminal, or `Esc` (the stop button) in
   the IDE console.

## Review a dataset

1. **Dataset**: pick a flora dataset (any `data/<id>/` whose `data.csv` has a
   `pdf_page` column).
2. **Source PDF**: picked for you when the dataset's `metadata.yml` cites
   the PDF path, or when `<FPM|TFSS>/<title>.pdf` exists; otherwise pick it.
   Restart the app to list a PDF downloaded after it started. The app does
   not check that it is the right PDF: `pdf_name` and `pdf_md5` are saved
   with each mark.
3. **Reviewer**: your name, saved with each mark.
4. **Rows**:
   - *Random N*: N rows drawn with the seed shown. With k above 0, each
     stratum (numeric, categorical, copy-down) gets at least k rows, or all
     of its rows if it has fewer.
   - *All rows*: every row of `data.csv`.
   - *Skip rows already reviewed* drops rows that already have a mark.
5. **Build queue**. Rows are in reading order: PDF page, then the line
   where the clause starts in the PDF text layer, so one passage serves
   several rows. The rows of one numeric clause run minimum, maximum,
   extreme minimum, extreme maximum. Rows whose clause is not found in the
   text layer (scanned PDFs) go last on their page. With no PDF open, rows
   are in page order only.

When every row in the queue has a mark, the app says so and the header
reads *complete*. **Next** on the last row says how many rows are still
unmarked; find them under **Queue** (no ✓).

For each row, the PDF moves to `pdf_page` and searches for the first words of
the verbatim clause (`trait_value_raw`, the yellow box). Read the passage,
then mark the row. Type a comment first, if any: a verdict saves the comment
and moves on.

| Key | Verdict | Use when |
| --- | --- | --- |
| `1` | Correct | Trait, value, value type, qualifier and taxon all match the source. |
| `2` | Wrong value | Right trait, wrong number, unit, value type, qualifier or category. Say which in the comment. |
| `3` | Wrong trait | The clause is scored under the wrong trait. Use this if both trait and value are wrong. |
| `4` | Wrong taxon | The clause belongs to another taxon (page break, key or note on the wrong species). |
| `5` | Should not be scored | The clause should not give a trait value at all. |
| `6` | Doesn't hold for this taxon | Copy-down rows only: read right at the higher rank, wrong for this taxon. |

`j` and `k` move to the next and previous row. Keys do nothing while the
cursor is in a text box. **Copy clause** puts `trait_value_raw` on the
clipboard, for `Ctrl+F` in the viewer when the search misses (scanned text,
hyphens, a clause over two lines).

**PDF viewer** settings in the sidebar:

- *Search first n words of clause*: 0 moves to the page only.
- *Reload PDF on each row*: turn on if Firefox does not follow a change of
  page.

The card also shows the value after the dataset's `metadata.yml`
substitutions and, under **Dataset questions**, the `questions:` from
`metadata.yml`. Cite a question in a comment as `question3`.

Click the trait name for its `config/traits.yml` entry: label, definition,
comments, and the allowed levels (the row's levels highlighted) or range. A
red *traits.yml* line appears only when the value fails that check: a level
not in `traits.yml`, or a number outside the range when the units match.

Only scored rows (`data.csv`) are in the queue. Unscored clauses stay in
`raw/trait_data.csv` with a blank `trait` and are not reviewed here.

## Marks

Marks go to `marks.csv` in this folder. Commit it with the review.

- One line per verdict. Marking a row again adds a line; the latest line wins.
- `row_number` is the row in `data.csv` at the time of review.
  `flora_rebuild()` can renumber rows, so rows are matched by `fingerprint`, a
  hash of `taxon_name`, `taxon_rank`, `trait`, `value`, `value_type`, `unit`,
  `trait_value_raw` and `pdf_page`.
- `data_csv_md5` and `pdf_md5` record the versions reviewed.
- `seed` is blank for *All rows*.
- The rest of the columns are a copy of the reviewed `data.csv` row, plus
  `substituted`.

## Limits

- Only tested in headless Chromium, which has no PDF viewer. Firefox's
  handling of `#page`, `#search` and a change of address has not been tested.
- Substitutions are matched on the whole value only.
- The app does not check that the PDF matches the dataset; the guess above
  is a convenience.
