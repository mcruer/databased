# databased

`databased` is an R package for turning a folder of Excel form submissions into
a tidy, queryable, file-based "database". It tracks the files on disk, reads
their raw contents, reshapes them against form templates, and stores the
results — along with logs and point-in-time snapshots — as `.rda` files under a
single configurable root directory.

It is built for a workflow where data arrives as periodically-updated Excel
workbooks (one workbook per submission, each tied to a named/versioned form),
and you want a reproducible pipeline that only re-reads and re-processes files
that have actually changed.

## Concepts

- **databased path** — a single root directory that holds the database. It is
  set via the `databased.path` option and is expected to contain `raw/`,
  `rda/`, and `log/` subdirectories.
- **file tibble** — a tibble with one row per file, carrying the file name,
  path, and a nested `metadata` column (size, modification time, form
  name/version, update flags, etc.). This is the central data structure that
  flows through the pipeline.
- **form name/version** — each submission is associated with a form template
  identified by a string like `name.v1.0.0`. The version can be embedded in the
  file name (using the `{(-...-)}` delimiter) or read from the top-left cell of
  the first sheet.
- **reforming** — raw Excel contents are reshaped into a tidy table using the
  matching form template (via the `reformR` / form-template machinery).
- **update flags** — `update_needed_raw` and `update_needed_form` track which
  files need re-reading or re-processing, so updates are incremental.

## Installation

`databased` is not on CRAN. Install it from source, e.g. with
[`remotes`](https://remotes.r-lib.org/):

```r
remotes::install_github("mcruer/databased")
```

In addition to the CRAN packages listed in `DESCRIPTION` (`dplyr`, `tidyr`,
`purrr`, `stringr`, `readr`, `tibble`, `lubridate`, `janitor`, `openxlsx`,
`clipr`, `rlang`, `magrittr`), the package relies on companion packages such as
`gplyr` and `reformR` for some of its helpers; make sure those are available.

## Setup

Point the package at your database directory. For the current session only:

```r
library(databased)
data_path("S:/data/databased")
```

To make the setting persist across sessions by writing it to your `~/.Rprofile`:

```r
set_databased_path("S:/data/databased")
```

`options_to_clipboard()` copies a ready-made `options(databased.path = ...)`
line to the clipboard for pasting into scripts.

## Typical workflow

```r
# 1. Build a tibble of the raw Excel files in the database's `raw/` folder
ft <- file_tibble_raw()

# 2. Read the contents of every sheet into a nested `raw_df` column
ft <- get_raw_xlsx(ft)

# 3. Reshape each raw form against its form template
ft <- reform_tib(ft)

# Later, after files change on disk, refresh incrementally:
ft <- update_all(ft)   # = update_raw_xlsx() %>% update_forms()
```

`update_file_tibble()` compares the recorded metadata against the current state
of the directory and flags added or changed files; `update_raw_xlsx()` re-reads
only those files, and `update_forms()` re-reforms only the rows that need it.

## Function overview

### Configuration
- `set_databased_path()` — persist `databased.path` to `~/.Rprofile`.
- `data_path()` — set `databased.path` for the current session.
- `options_to_clipboard()` — copy an `options(...)` snippet to the clipboard.
- `confirm_slash()` — ensure a path ends with a trailing slash.

### Discovering files
- `file_tibble()` — build a file tibble from one or more folder paths.
- `file_tibble_x()` — file tibble for a named subdirectory of the database root.
- `file_tibble_raw()`, `file_tibble_data()`, `file_tibble_log()` — presets for
  the `raw/`, `rda/`, and `log/` subdirectories.
- `nest_metadata()` — collapse metadata columns into the nested `metadata` column.

### Reading and reforming
- `get_raw_xlsx()` — read all (or regex-selected) sheets into a `raw_df` column.
- `add_form_name_version()` — manually assign a form name/version.
- `get_form_template()` — look up a form template by name and version.
- `reform_tib()` — reshape raw form data using the matching template.

### Incremental updates
- `update_file_tibble()` — detect added/changed files and set update flags.
- `update_raw_xlsx()` — re-read files flagged for a raw update.
- `update_forms()` — re-reform files flagged for a form update.
- `update_all()` — run the raw and form updates in sequence.

### Storing and loading data
- `database_it()` — save an R object as `<name>.rda` under `rda/`.
- `load_data()` — load a named dataset from `rda/`.
- `projects()`, `approvals()` — convenience loaders that return specific
  datasets as tibbles.

### Logging
- `get_log()` — load a log object from `log/`.
- `log_it()` — append an entry to a log and save it back.

### File-name helpers
- `subset_file_path()`, `subset_file_name()` — split a full path into its
  directory and file-name parts.
- `add_form_to_file_name()` — embed a form name/version into a single file name.
- `add_form_to_all_file_names()` — do the same for every file in a folder.

### Data manipulation
- `slice_changes()` — keep only rows where a value changed within a group
  (ignoring changes to/from `NA`).
- `snapshot_data()` — produce a point-in-time snapshot of a dataset as of a
  given date, filling values down and keeping the latest record per identifier.

## License

MIT. See `LICENSE` / `LICENSE.md`.
