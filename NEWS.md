# framework 2.2.0

* User logins and credentials ignore project dotenv settings. Set
  `FW_CLOUD_URL` in the shell when supplying `FW_CLOUD_TOKEN` or an
  external `FW_TOKEN_FILE`. A file written by `cloud_login()` remembers
  its server through the saved login.
* `publish_data()` and `publish_dir()` verify private S3 destinations
  before uploading and keep the upload and tracking metadata private.
* Path-based saves use the catalog delimiter. Recreating a missing file
  keeps its lock. Saving externally changed contents cannot silently
  reset a locked hash. Use `data_add()` after reviewing the change.
* Model exports omit variable summaries that cannot be verified against
  the fit. Cache writes, `cache_forget()` and `cache_flush()` restore
  previous files if SQLite cannot commit.
* Directory and HTML asset bundles omit `.env` and `.env.*` files at every
  level, even with `include_private = TRUE`.
* Publishing now handles survival curves and tests, model comparisons,
  estimated marginal means, specialized regression and machine learning
  summaries, forecasts, indexed series, grid graphics, and formatted tables.
  Fitted models are summarized locally. Survival curves retain fitted
  times and strata. Direct table exports preserve row labels and use
  round-trip precision for finite doubles. Passing a Surv response, draws
  data frame, or chain matrix directly shares its values.
* Mixed-model exports use the named t or z statistic, including when
  lmerTest adds a degrees-of-freedom column. Coefficient test matrices
  keep their column names in both JSON and CSV. Publishing stops before
  rendering an animation as an empty image or mistaking formatted tables
  for paths. Robust fits use their own coefficient tables. Chi-squared
  results from unnamed matrices have valid column names.
* Haven imports clear metadata with the API available in the installed
  version. New projects handle an unset Git identity without a warning.
* `cloud_sync()` backs up an existing mirror even when its sync state
  is missing. A failed backup stops the pull before overwriting edits.
* `capture_output()` restores the caller's message destination, including
  after an error or interrupt.
* Direct data saves keep separate locks for CSV and RDS files with the
  same base name. Reading a CSV by path respects its saved delimiter.
  `data_verify()` accepts shorthand and mixed catalog entries.
* Output saves reject parent paths, linked subfolders, and directory
  collisions. Reports cannot replace or move locked data.
* Cache refresh respects data locks and keeps the previous value if
  computation fails. Cache cleanup removes only unchanged registered files.
  Cache files are staged before replacement, and the database updates each
  entry and its dependencies together. Expired entries keep their
  dependencies until recomputed or cleared. Cache names cannot contain
  a `..` path component, and a cache cannot replace the project database.
* Site-root publishing respects `overwrite = FALSE`, omits notebook
  sources from rendered folders, and checks for destination conflicts
  and symbolic links before replacing a site.
* `db_transaction()` rolls back on interrupts and early returns. Connection
  pools no longer reuse a name across different projects or settings.
* Project discovery recognizes `settings.yaml` and works more than ten
  folders below the root. Unloading the package removes its plot hooks.
* `git_security_audit()` now flags data files with password or passwd in
  their names in Git history.

# framework 2.1.10

`targets` pipelines share `framework.db`, plus security, publishing, data,
and settings fixes.

`targets` pipelines:

* The starter `_targets.R` for the `targets` tool loads `framework` and calls
  `scaffold()`. The prior starter left `framework` unloaded, so its example
  failed. Its commented examples resolve catalog paths outside the targets, so
  a catalog edit that points an entry to another file reruns its targets. The
  examples track a catalog entry's file and a saved table as file targets. A
  comment notes that parallel workers attach only the packages in
  `tar_option_set()`.
* Every `.gitignore` template ignores `_targets/` because the store's cached
  objects can hold private data. `adopt()` adds the same rule.
* Connections to `framework.db` wait up to 30 seconds for another process's
  lock. Parallel workers, such as `targets` under `crew`, previously failed
  with "database is locked" when writing integrity and output records.
* Record writes to `framework.db` for data integrity, results, cache, and
  metadata take the write lock before checking for an existing row. Two
  workers recording the same name at once previously failed with "UNIQUE
  constraint failed".
* SQLite connections from `db_connect()` and `db_query()`, including the
  `framework` connection, wait up to 30 seconds for another process's lock.
* `data_read()` creates `framework.db` tables when called with a catalog name
  in a project that has never run `scaffold()`. Previously it warned "no such
  table: data" and skipped the integrity record.

Security and publishing fixes:

* `publish(visibility = "private")` to a storage bucket checks that S3
  reports the bucket private, then uploads without a `public-read` ACL. A
  public bucket stops the publish before any upload.
* A named storage bucket's settings win over `S3_*` and `AWS_*` variables,
  which fill only the fields it leaves out.
* `scaffold()` no longer commits. It ran `git add -A` in an enclosing
  repository with no commits, which could commit `.env` and data.
  `project_create()` still makes the first commit.
* The pre-commit hook and `git_security_audit()` read git's output
  NUL-separated, so quoted and non-ASCII file names are checked, and
  correctly ignored ones are no longer flagged.
* Settings the pre-commit hook can't read block the commit and say why. They
  used to turn every check off.
* `publish_structure()` and `fw_structure()` compare names in Unicode NFC,
  stop when an ignored path matches no name on disk, and show a folder with
  its own git repository (a nested repository or submodule) as a file count.
* The gitignore coverage check reports private data when there is no
  `.gitignore`. `git_security_audit(auto_fix = TRUE)` writes a flagged file's
  own path, escaped, instead of `x.csv/` folder rules.
* Project specs, layers, and their JSON Schemas refuse paths with a `.git`
  segment in any case, such as `.git/config` or `.git/hooks/pre-commit`.
  Project creation runs git with no fsmonitor command and no hooks.
* `view()` escapes a plot's `str()` output.
* Opening a new project's folder passes its path as one quoted argument.
* Token files are created owner-only, not written and then restricted.
* `publish(to = "github")` stops when git stages nothing, such as an ignored
  `published/` folder, instead of reporting a URL.
* Skill paths with a backslash and unsafe skill names are refused.
  `.DS_Store`, `Thumbs.db`, `ehthumbs.db`, `desktop.ini`, `Icon\r`, and
  `._*` files no longer mark a skill edited, and skill hashes skip them.
* `pull_data_registry()` refuses entries whose paths leave the project.

Data, settings, and config fixes:

* `data_save()` and `data_add()` from a subfolder update a split data
  catalog (`data: settings/data.yml`) at the project root, not a stray copy
  under the working directory.
* `upgrade()` migrates inline connections in every environment section, so
  `production:` keeps its own hosts. A section's `options:
  default_connection` becomes `default_database`.
* `add_project_to_config()`, `remove_project_from_config()`, and
  `configure_global(settings)` stop when the global `settings.yml` or
  `projects.yml` can't be parsed, instead of writing defaults over it.
* Interactive setup copies settings from the legacy `~/.config/framework`
  folder only when R's `settings.yml` is absent, and never over an existing
  file. A blank author name no longer triggers it.
* `data_read()` by file path checks the lock of the catalog entry or
  framework.db record for that file, as a read by name does.
* File hashes stream from disk, so files over 2 GB hash. Hashes are
  unchanged.
* `env('VAR')` with single quotes, and defaults with commas
  (`env("VAR", "a,b")`), resolve in settings.
* `data_read(path, delim = )` applies to `.txt` and `.dat` files, and to
  `type: tsv` entries with a `delimiter`.
* `data_save()` to a `type: tsv` catalog entry writes tabs.
* `data_add()` with no `name` stops when the derived name already points to
  another file, such as `inputs/raw/2024/survey.csv` and
  `inputs/raw/2025/survey.csv`. Pass `name =` to add the second.
* `pull_skills()` refreshes only a section headed exactly `## Skills`.
* `save_report()` and `save_notebook()` stop when the copy or move fails,
  instead of reporting success.
* A settings file rewritten whole keeps numbers as written: `5000000000`,
  `1.10`, `0x1F`, and `017` no longer become `NA`, `1.1`, `31`, and `15`.
* `bootstrap()` writes typed `.env` values with quotes the `.env` reader
  reads back, so `ab"cd` stays `ab"cd`.
* SQL Server connections take `trust_server_certificate: true` for a server
  with a self-signed certificate. Without it the driver checks the
  certificate; `TrustServerCertificate` was always `yes` before. Connection
  pools read `false` as false.
* `publish()` takes a data frame with nested data-frame or matrix columns,
  spread into `b.x`, `b.y` columns.
* `status()` lists a directory key with several folders.
* `settings_write(section = )` replaces a section that holds a list.
* `scratch_capture()` names long inline expressions, and writes the
  configured scratch folder under the project root from a subfolder.
* `view()` shows a model; its YAML tab says there is no YAML view.
* `cache_remember()` evaluates its expression once; a quoted call is cached
  as the value. A byte-compiled function in `depends_on` hashes the same as
  before compiling.
* `ai_regenerate_context()` reads a legacy `config.yml`, instead of
  regenerating sections from empty settings.
* `presentation.qmd` keeps a project title with quotes or backslashes.
* A project name with no ASCII letters or digits gives `project.Rproj` and
  `project.code-workspace`. Such a notebook name is an error, not `.qmd`.
* `bootstrap_project_init()` doesn't replace an existing `init.R` unless
  `overwrite = TRUE`.
* `db_execute_file()` keeps PostgreSQL `E'...'` strings with escaped quotes
  whole.

# framework 2.1.9

Transparent figures: published plots have no canvas, so they take the color of
the page that shows them, light or dark.

Changes:

* `publish()` saves ggplot, patchwork, bayesplot, lattice, and recorded base
  plots on a transparent background, in the SVG and in the PNG fallback.
* A ggplot or patchwork whose theme paints a white `plot.background`, as
  every built-in theme does, has it blanked. Panels, strips, and legends keep
  their fills. A non-white `plot.background` is the author's and stays.
* `publish(plot, background = "keep")` saves the figure on white, as before.
  `options(framework.figure_background = "keep")` sets that for a session.
* `figure.phiz.json` is unchanged: it comes from the plot as written.
* A `bayesplot_grid()` is already drawn when published, so its plots keep
  their white backgrounds.

# framework 2.1.8

Table slices: publish some of a data frame's rows, with the row count and
column summaries over all of them. Matches Framework Cloud's table `slice`.

Changes:

* `publish(df, rows = 20)` sends the first 20 rows. `rows = c(first = 3,
  last = 3)` sends both ends, `rows = c(last = 5)` the last rows, and
  `rows = 0` a column profile with no rows. The reader says which rows it
  shows, such as "Showing the first 3 and last 3 of 344 rows." Use it in
  place of `publish(head(df))`, which publishes a 6-row table, and
  `publish(glimpse(df))`, which publishes every row.
* `rows` is checked before any conversion: a single non-negative whole
  number, or numbers named `first` and/or `last`, each one non-negative whole
  number. `list(first = TRUE, last = 2)` and `list(first = 1, middle = NULL)`
  are errors.
* A storage bucket (`to = "bucket"`) refuses `rows`: its plain CSV can't
  record which rows were sent. Framework Cloud and bundle destinations take
  it.
* Tables wider than 200 columns send summaries for their first 200 columns,
  as framework-py does, instead of none.
* A sensitive project still asks before publishing a slice or a profile.
* The offline reader names a slice's rows, marks the gap between its first
  and last rows, and shows a profile without a table. A profile claims
  summaries only for the columns that have them.

# framework 2.1.7

Live charts for more ggplots.

Changes:

* A ggplot whose `annotate()` reaches the panel edges (`xmin = -Inf`,
  `xmax = Inf`), such as a shaded band, keeps its plot description in a
  faceted plot. phiz draws the annotation in every panel; it needs phiz
  0.6.7 on Framework Cloud. Positioned layers whose edge-to-edge rows differ
  between panels still publish as an image only.
* A `facet_wrap()` plot description carries ggplot2's own grid, so three
  panels stay in one row instead of phiz's two columns.
* A constant in `aes()`, such as `aes(xmin = -Inf)`, no longer stops the
  plot description under ggplot2 4.

# framework 2.1.6

Project structure artifacts: a folder tree, with notes on its paths, that a
tutorial or course page embeds to explain how a project is laid out.
Flattening an artifact's versions keeps only its newest. Matches Framework
Cloud's `tree` artifacts and version flattening.

Changes:

* `fw_structure()` prints a project's folder tree and uploads nothing.
  Ignored files are listed by name with the `.gitignore` rule that ignores
  them, up to 20 per folder and rule:

  ```
  my-project/
  ├── data/
  │   ├── private/  private · 1 file
  │   └── raw/      ignored by data/raw/ (.gitignore:1) · 2 files
  ├── outputs/
  │   ├── table.csv
  │   └── fit.rds   ignored by *.rds (.gitignore:2)
  └── README.md     Start here
  ```

* `publish_structure()` prints the tree as it will publish, uploads it to
  Framework Cloud as `<slug>.json` with `kind = "tree"`, and prints
  `Published version N.`, `Share:`, and `Manage:`. The default slug is
  `structure`, or `structure-<folder>` for one subfolder.
* Names of ignored and private paths are never published. An ignored folder
  publishes as its name, rule, and file count, and ignored files as one
  group per folder and rule, with a count. A private folder, or a folder
  below `depth`, publishes as its name and file count. `.git` and `exclude`
  matches are left out, and symbolic links publish as files. A rule from the
  global excludes file or `.git/info/exclude` publishes as `global` or
  `info/exclude`, never its path. File counts stop at 10,000.
* With git installed and the project in a work tree, git decides what is
  ignored. Otherwise the project root's `.gitignore` is read on its own.
* Both take `path` (one folder or several), `depth`, `exclude`, `notes`,
  `open`, `highlight`, and `ignored = "hide"`. `notes`, `open`, or
  `highlight` naming a path not in the tree stops before anything uploads.
* `display` takes `notes` and `ignored`, the project structure embed
  settings.
* `flatten_versions()` keeps only an artifact's newest version on Framework
  Cloud, as version 1. Older versions and their files are deleted for good,
  Trash included. Links and embeds of an old version open the newest one,
  and collection and report pins move to version 1. It asks first in a
  console (default No); scripts pass `confirm = TRUE`. `project` names the
  project when several have an artifact with the slug.
* The static reader's table download is the whole table: Download CSV (or
  TSV) gets the published file when the page shows part of the table, and
  every row otherwise. The preview wording is gone.

# framework 2.1.5

Publishing to Framework Cloud prints the link to share and the link to
manage the artifact. Matches Framework Cloud's `embed_link` and
`artifact_url`, and its DAG embed defaults.

Changes:

* After a publish to Framework Cloud, Framework prints the version, then
  `Share:` and `Manage:` links:

  ```
  Published version 3.
  Share:  https://framework.pub/go/az7h
  Manage: https://framework.pub/artifacts/123
  ```

  `Share:` is the link people open and paste into a blog or a site that
  takes Framework embeds: a public artifact's short link, or an unlisted
  artifact's own link. A private artifact, or one with a password, has
  none. `Manage:` is the owner's page for the artifact. The returned URL
  carries them in its `embed_link` and `artifact_url` attributes. An older
  server sends neither, and Framework prints `Published version N: <url>`
  as before.
* A DAG embeds as its drawing alone: its `description`, `analysis`,
  `dagitty`, and `code` display settings start off. Turn them on with
  `display = list(analysis = TRUE, code = TRUE)`. The documentation no
  longer says every setting starts on.

# framework 2.1.4

Display settings choose what an artifact shows when another site embeds it, including whether it links back to Framework Cloud (`credit`).
Matches Framework Cloud's artifact display settings.

Changes:

* `publish()`, `publish_notebook()`, `publish_dag()`, `publish_snippet()`,
  and `fw_snippet()` take `display`, a named list or named logical vector
  of settings to change: `display = list(analysis = FALSE, code = FALSE)` or
  `display = c(legend = FALSE)`. The settings are `title`, `description`,
  `author`, `details`, `variable_tips`, `column_summaries`, `output`,
  `links`, `legend`, `analysis`, `dagitty`, `code`, and `interactive`.
  Framework Cloud keeps them for every version, and a publish changes only
  the settings it names. A name that isn't a setting, or a value that isn't
  `TRUE` or `FALSE`, stops the publish before anything uploads. GitHub
  Pages, folders, and storage buckets ignore `display`, with a message.

# framework 2.1.3

DAGs publish to Framework Cloud. Matches Framework Cloud's `dag` artifacts
and framework-embed 0.7.0.

Changes:

* `publish()` takes a dagitty graph or a ggdag `tidy_dagitty` and publishes
  it as a DAG: the DAGitty model text with its roles and positions, ggdag's
  labels, and what dagitty computes from it. Framework Cloud lays it out and
  draws it. With an exposure and an outcome, the minimal sufficient
  adjustment sets are included (`[[]]`: no adjustment needed; `[]`: none
  exists), and the testable implications always are. A computation that
  fails is left out.
* `publish_dag()` adds `code`, the R code that built the graph, `labels`,
  which win over ggdag's, and `effect = "direct"` for direct-effect
  adjustment sets.
* Positions keep the picture drawn in R. ggdag draws y pointing up and
  dagitty draws it pointing down, so a `tidy_dagitty`, or a dagitty graph
  published while ggdag is loaded, has each `pos` y negated in the DAGitty
  text. A dagitty graph published without ggdag keeps its positions.
  `publish_dag(y = "up")` or `y = "down"` says which way they were written.
* dagitty and ggdag join Suggests.

# framework 2.1.2

Changes:

* `data_read()` no longer prints a catalog entry's `description` on each read
  by default. Set `print_description_on_read: true` under `scaffold:` in
  `settings/scaffold.yml` (or `settings.yml`) to print descriptions as
  `Note: <name>: <description>`. `data_list()` always shows descriptions.

# framework 2.1.1

App projects (Shiny and Plumber) set up as apps, and a clone with no project
token says how to link it.

Changes:

* An app project's AGENTS.md describes the app: where its code goes, how to
  run it, and how to add packages. It has no `scaffold()`, Data Management, or
  Workflow Guidelines sections, and no longer suggests `auto_attach`.
* An app project gets no `scaffold.R`, no Quarto settings, and only the
  workflow and editor keys under `scaffold`. Its package defaults leave out the
  tidyverse, and its default skills are `framework-packages` only. Its
  settings name no framework database connection.
* The VS Code workspace maps `.qmd` and `.Rmd` files only when the project
  uses Quarto.
* Workflow Guidelines appear only when the `framework-workflow` skill is
  installed, since they point at it.
* `pull_all()`, `pull_skills()`, `pull_data_registry()`, `ledger_push()`,
  `ledger_list()`, and `publish()` name `fw project link --from SLUG` when the
  project has no token, as in a fresh clone.

# framework 2.1.0

Skills lock v2. `.framework/skills.lock.json` records each skill copy
separately, so pull, push, upgrade, and `skills_copy()` judge every copy the
same way, and a new `skills_move()` moves a copy or switches the skill it
tracks. The lock format changes: framework 2.0.17 and earlier can't read a
project after this version writes its lock. Update every checkout that
shares the project.

Changes:

* The lock is schema 2: one entry per skill identity (a Framework built-in,
  a Cloud skill and its variant, setup text, or a local skill), a record per
  copy, and the hashes known for the identity. A schema 1 lock is read and
  migrated in memory, and written as schema 2 only when a command changes
  it. A lock newer than schema 2 stops with an upgrade message.
* One planner decides every skill command: `pull_skills()`, `pull_all()`,
  `push_skills()`, `push_all()`, `upgrade()`, `skills_copy()`, and adding or
  switching assistants. The rules are in
  `docs/architecture/skills-lock-v2.md`; the 88 cases in
  `inst/conformance/skills/` run in the tests and are shared with
  framework-py and fw.
* A copy is unedited only when it matches what the last sync wrote there. A
  copy reverted by hand to an older version is an edit and is kept.
* A skill is matched by its identity, never by its folder name. A folder
  that tracks another skill, or another variant, is kept, and the row gives
  the `skills_move()` call that switches it. Setup text never replaces a
  built-in tracked on Cloud.
* A missing copy next to unedited copies is restored. A missing copy next to
  an edited one is diverged, with the `skills_copy()` call that copies the
  edit there. Copies that differ are diverged only when one is edited; the
  hint copies the edited copy, or, with two edits, asks you to pick.
* A new assistant folder gets the setup's skill when the existing copies are
  unedited, for Cloud skills too. When the project holds a newer version
  than the setup names, the new folder gets the project's copy.
* `skills_move()` moves a tracked copy to another folder, records a move
  made by hand (such as `.claude` renamed to `.agents`), or switches a copy
  to your own Cloud skill, a built-in, or another variant. Pull and push
  print it when a tracked copy's folder is gone next to an untracked folder
  of the same name.
* `skills_copy()` gives the copy the source copy's record, so an edited
  source makes an edited copy.
* An offline pull lists your own Cloud skills as unavailable instead of
  leaving them out. A built-in last updated from Cloud is kept offline and
  by `upgrade()`.
* `upgrade()` writes nothing into a skill whose copies diverged.
* Rare states stop with an error code and write nothing: two schema 1 lock
  entries for one skill at different versions (`lock_migrate_conflict`),
  two setup skills whose folders are one folder on a case-insensitive
  volume (`paths_alias`), and `skills_copy()` of a missing or invalid source
  or onto an invalid target. A first push that stopped before Cloud replied
  is refused (`first_push_pending`) until you check Cloud.
* Unedited copies at different versions update only to a version that knows
  them all; otherwise they are diverged, so a partial pull never leads to a
  downgrade.
* A failed install never deletes what it wrote: the copy goes to
  `.framework/skills-backups/` and the error names it.
* After a push, only copies that hold the pushed files take its record.
* A push stops (`lock_changed`) when the skills lock changed while it waited
  for confirmation, and sends nothing.
* Push recognizes a skill folder renamed by hand (its files match a tracked
  copy that is gone, even when the skill has other copies) and suggests `skills_move()`, never `skills_sync()`.
* `skills_move()` undoes its renames when a later step fails, and names any
  it can't undo.
* Push skips a skill whose edited files Cloud already has, and records
  Cloud's version (status `current`).
* `pull_all()` applies a pull whose only change is the lock, such as a new
  Cloud version with the same files.
* Result rows carry `reason_code`, `hint_key`, and `hint_args` beside the
  prose `reason` and `hint`. `pull_skills()` returns its `steps`.
* `inst/templates/skill-history.json` is schema 2: bundle hashes per skill
  and variant, regenerated by `data-raw/skill_history.R`.
* The spec schemas accept `sync.known_hashes`, the hash of every version of a
  Cloud skill. Pull treats them as known versions, so an unedited older copy
  with no record is updated.

# framework 2.0.19

Skill sync bug fixes, and R CMD check passes on CI again.

Changes:

* `upgrade()` leaves a skill alone when its copies differ, as `pull_skills()`
  does, and names `skills_copy()` to make them match. Before, it could update
  one copy and leave the other.
* `pull_skills(overwrite = TRUE)` never replaces a built-in tracked on Cloud
  with inline setup text. The copy is kept.
* An offline `pull_skills()` reports each custom skill tracked on Cloud as
  unavailable. Before, those skills were left out of the report.
* The brms tests skip when rstan can't compile a model, and ggrepel and
  palmerpenguins are listed in Suggests for the tests that use them.

# framework 2.0.18

Live ggplot charts on Framework Cloud follow ggplot2 more closely. Needs phiz
0.6.6, which framework.pub runs.

Changes:

* Facet panels keep their factor order.
* `geom_abline()` translates, drawn across each panel. It needs the same
  lines in every panel and untransformed axes.
* Error bars carry their cap width, and stacked histograms stack their
  groups in ggplot2's order.
* Horizontal bars and other discrete y axes put the first level at the
  bottom, as in ggplot2. This comes from phiz 0.6.6 and needs no change in R.

# framework 2.0.17

`data_save()` to a name already in the data catalog keeps that entry's
description, notes, and other fields. Matches framework-py and Stata's
`fw_save`.

Changes:

* `data_save()` by a catalog name writes to the entry's own path, in its
  type and delimiter, and changes only the entry's lock. A `type` or
  `delimiter` that differs from the entry is an error. Before, the save
  replaced the whole entry and dropped `description`, `notes`, and `locked`.
* `data_add()` to an existing name updates the entry and keeps its other
  fields. Its message says whether the entry was updated or added.
* The Python create conformance fixtures list a `.gitkeep` in every empty
  folder, as framework-py now writes them.

# framework 2.0.16

Published ggplots carry a phiz plot description, so Framework Cloud draws
them as live charts that follow the page's light or dark mode, with the
image as the fallback. Older Framework Cloud servers keep showing the
image.

Changes:

* Publishing a ggplot writes `figure.phiz.json` beside its SVG or PNG: the
  plot as a phiz plot description (format 1). Framework Cloud receives it in
  the `plot_description` field and can draw the figure as a live Vega-Lite
  chart in the page's light or dark mode. The image stays as the static
  fallback. The description is translated from `ggplot_build()`, so smooth
  fits and bands, histogram bins, and summaries carry R's numbers. Legends
  keep the mapped variable's levels. ggplot2's default hue palette and
  default gradient become no palette, so the page chooses the colors. Points,
  lines, paths, columns and bars (stacked, dodged, and filled), histograms,
  smooths, error bars, line and point ranges, horizontal and vertical
  reference lines, text, ribbons, areas, segments, rectangles, and
  annotations reaching the panel edges translate, with `facet_wrap()`,
  `facet_grid()`, `coord_flip()`, and `coord_cartesian()` limits. Anything
  else writes no description, and a failed translation never fails the
  publish.

# framework 2.0.15

`skills_copy()` copies a skill between assistant folders, and skill sync
keeps every copy of a skill in one lock entry. Matches framework-py and fw.

Changes:

* The AI assistants guide lists known limits of skill sync: one skill per
  folder name, copies between assistant folders made with `skills_copy()`
  (a copy made by hand isn't tracked), one spelling per folder on macOS, and
  a refused command changes nothing.

* `skills_copy()` copies skills from one assistant skills folder to the
  others, as from `.claude/skills/` (Claude Code) to `.agents/skills/` (Codex
  and Copilot). Use it after editing one copy of a skill. Until the copies
  match, `skills_sync()` stops for that skill, and `push_skills()` reports it
  as failed and continues with the others. `from` and `to` take `"claude"`
  or `"agents"` (`"codex"` and `"copilot"` also name `.agents/skills/`).
  `from_dir` and `to_dir` take other project folders. They can't be empty or
  absolute, or contain `..` or `:`. They can't be the same folder or one
  inside the other, and the target can't be in or contain `.framework/`.
  Without `to`, it copies to every other assistant skills folder in the
  project. `skills` limits the copy to named skills.
* A skill is a folder with a regular `SKILL.md` file. Folders whose names
  start with `.` are skipped, because copies are staged in them.
  `skills_copy()` copies a skill's `SKILL.md` and syncable companion files,
  with executable modes. Excluded files, such as `.env`, are not copied and
  stay in the target. Other files only in a replaced copy are removed from it
  and kept in the backup. Replaced copies are backed up to
  `.framework/skills-backups/` and keep their folder permissions. The result
  and messages name each backup. Identical copies are left alone. Skills
  only in a target folder are listed, left alone, and not read. When the
  source skill is tracked in `.framework/skills.lock.json`, a real run adds
  each copy's path to its entry, keeping the last synced version, so the
  copies sync as one skill and `push_skills()` then pushes the edited
  skill. An untracked source leaves the lock alone. `dry_run = TRUE` reports
  and writes nothing.
* A real `skills_copy()` run takes the skill sync lock, then reads and
  checks every source and target before writing. A target that isn't a
  folder fails in a dry run too. If a copy fails or is interrupted, the
  copies already made are undone. A copy that can't be restored is named
  with its backup, including the one being installed.
* `skills_sync()` names both copies of a diverged skill and the
  `skills_copy()` call that reconciles it. When one copy is missing, the
  call copies from the copy that exists to the missing one.
* `pull_skills()` updates an unedited skill in every assistant folder. Before,
  in a project with both `.claude/skills/` and `.agents/skills/`, it updated
  the first copy and reported the second as locally edited, leaving the two
  copies different. It now plans every skill before writing. Just before
  writing a copy, it checks the copy again: one edited since the plan is
  kept and reported as locally edited. A failed write names the skills
  already written, including one written before its tracking was saved.
* `pull_skills()` reports a skill as diverged when its tracked copies differ
  or one is missing. It writes no copy of it, leaves its lock entry alone,
  and gives the `skills_copy()` call that reconciles it. Before, it could
  report diverged copies as up to date and move the lock to an older
  version. In a new assistant folder, an edited copy, or one tracking your
  own or a Cloud skill, is reported the same way instead of being filled
  with an older or built-in copy. A skill that tracks your own Cloud skill
  is never replaced by a built-in, even with `overwrite = TRUE`, and no
  skill moves to an older version.
* Skill tracking keeps one lock entry per skill. A path joins a skill's
  entry only explicitly: through `skills_copy()`, or a Cloud install of the
  same skill ID. A folder name or matching bytes never join a path to a
  skill, so a standalone skill with the same name keeps its own identity.
  Lock files from earlier versions with two entries for one Cloud skill
  (same server, ID, and variant) are merged when read; R and Python
  variants stay separate. `pull_skills()` finds a skill's entry by its
  identity, even after switching assistants, and plans every path in it,
  custom folders included, so the copies move to the same version. When
  some copies can't be updated, the skill is diverged and nothing is
  written. `pull_skills()` plans each lock entry on its own: two skills that
  share a name get their own status and hint, a repair hint only copies
  within one entry, and a diverged or broken entry (reported as `failed`,
  with its reason) never stops another. A copy no entry tracks, beside a
  tracked one, is reported and never written or joined. `skills_copy()`
  reports and records paths as the filesystem spells them (skill folder
  included), and reads the lock before writing anything. `skills_sync()`
  refuses a symlinked path as typed, then resolves a case alias to the
  tracked path, whatever spelling the lock holds.
* A skill entry whose tracked folders are gone (after switching assistants)
  is reported as `missing`, and an untracked copy beside it as kept, with
  how to track it. A copy tracking a different Cloud skill than the setup
  names is kept with that reason. When every copy of your own Cloud skill
  is gone, `pull_skills()` restores it from that skill when signed in, and
  otherwise reports it as missing. A folder pulled under another spelling
  is never also reported as removed. `pull_all()` lists diverged and failed
  skills in its top-level `failed`.
* A repair hint names a `skills_copy()` call only when that call copies
  this skill. Copies tracked under different names, or a missing copy whose
  name is taken by another folder, get an explanation instead.
* `pull_skills()` judges every folder of a skill against the lock as it
  was before the pull, so an update reaches `.claude/skills/` and
  `.agents/skills/` alike. A pull whose bytes match records the setup's
  newer version, never an older one. `restored` names only the copies
  written, and the message lists tracked copies whose folder is gone.
* No pull or install moves a skill to an older version, whatever its ID
  (`framework:` IDs included), or replaces your own or a Cloud skill's
  identity, whatever the source (Cloud, inline setup content, or the
  package). When a skill is reported as diverged, nothing is written for it
  in any folder.
* Offline, `pull_skills()` leaves a skill tracked on Cloud as it is and
  reports it as not pulled. Before, a pull from the package skills could
  clear its Cloud ID, server, and version.
* When every tracked copy of a skill is missing, `pull_skills()` installs it
  again and reports it as `restored`, and `push_skills()` reports it as
  missing.
* `pull_skills()` says a skill that tracks your own Cloud skill is kept as
  yours. With `overwrite = TRUE`, an edited copy of it is reset (after a
  backup) to that same skill's Cloud version, the same or a newer one, as on
  main. A different identity (another Cloud skill, a built-in, or setup
  content) never replaces it. The message says what `overwrite = TRUE`
  would do.
* Skill commands use one vocabulary, shared with framework-py and fw. Pull
  statuses are added, restored, updated, current, edited, replaced,
  diverged, missing, removed, unavailable, failed, kept (belongs to a
  different skill), and untracked (a copy not in the lock). Push statuses
  are pushed, refused, missing, untracked, cancelled, and failed. Each row
  that isn't a plain success has a `reason` and, when there is one, a `hint`
  with the exact command. `pull_all()` and `push_all()` count failed,
  diverged, and missing skills in their top-level `failed`, in dry runs
  too. The hint for an untracked copy is two `skills_copy()` calls that
  join it to the tracked skill, keeping its identity; `skills_copy()` may
  copy an untracked folder onto a tracked one for this.
* A Cloud skill's identity is its server, skill ID, and variant together.
  A copy tracking another variant or server of the same ID, or any other
  Cloud skill (published `framework:` skills included), is kept with the
  reason and never replaced. `skills_copy()` refuses a target that another
  skill tracks, in dry runs too. `skills_sync()` finds a skill's entry by its
  paths only, and a new entry never reuses another entry's key.
  `push_all(dry_run = TRUE)` lists failed and missing skills in its
  top-level `failed`.
* `pull_skills()` reads only the enabled assistants' skills folders and the
  paths the lock tracks, so a file at a disabled assistant's path doesn't
  block the enabled one. Configured paths are matched to the lock by
  filesystem identity. A tracked skill the setup doesn't list, with every
  copy gone, is reported as missing. With three or more copies, a
  divergence hint names a `skills_copy()` call for each other copy. `upgrade()` and project
  creation report a skill install that was declined as kept.
* `push_skills()` reports a skill with a missing tracked copy as failed,
  with the `skills_copy()` call that restores it. A skill with a file it
  can't read or sync, such as `draft notes.md`, fails only that skill.
* `skills_copy()` refuses a `from_dir` in or over `.framework/`, and keeps
  the folder modes of excluded folders it carries over, such as
  `.env.local/` and `node_modules/`.
* Skill commands treat a folder or file that can't be looked up or read as
  an error. Before, unreadable folders were skipped. A file name containing a
  backslash is an error, and paths with `:` are refused. On Windows,
  junctions count as links. When a skill install fails or is interrupted
  and an old copy can't be restored, the error names it and its backup.
  Names starting with `.` in a skills folder, and excluded names in a
  skill, are skipped before they are checked. A replaced skill keeps its
  folder permissions. The list of executable files on Windows is always
  written as a JSON array (a single path written as a string by earlier
  versions is still read).

# framework 2.0.14

Code snippets publish a chunk's code and the text it printed. Matches
Framework for Stata 0.3.5 and framework-embed 0.5.0.

Changes:

* `publish_snippet()` publishes a chunk of a Quarto or R Markdown notebook to
  Framework Cloud as a code snippet: its code and the text it printed, as the
  rendered notebook shows them. Under `quarto render` or
  `rmarkdown::render()`, `library(framework)` records each chunk's code,
  output, messages, warnings, and errors through knitr's output hooks, without
  changing the rendered document. Plots are left out, and knitr's `## `
  prefix is removed. Outside a render, `publish_snippet()` publishes nothing
  and says why. It never runs the chunk again.
* `fw_snippet()` runs a braced block in an R script, prints its output, keeps
  its assignments, and publishes its code and printed text as a code snippet.
* Both take `output = FALSE` to publish the code alone, `folded` to fold or
  open the output, and `links` to a notebook and a model artifact. A snippet
  names its file, chunk label, code lines, and commit. It names the
  repository only when `repository` is passed or `publish.repository` is set
  in `settings.yml`.
* Publishing a code snippet that matches its newest version reports
  "Unchanged, still version N". Framework Cloud adds no version for it.

# framework 2.0.13

Bayesian models publish their posterior. Matches framework-py 0.1.0.dev26,
Framework for Stata 0.3.4, and framework-embed 0.4.0.

Changes:

* `publish()` accepts Bayesian models from brms and rstanarm (`stan_glm()`,
  `stan_glm.nb()`, `stan_lm()`, `stan_aov()`, `stan_glmer()`, `stan_lmer()`,
  and `stan_glmer.nb()`). The model artifact sets `inference` to
  `"bayesian"`. Each parameter has its posterior mean, posterior SD, 95%
  equal-tailed credible interval, R-hat, and bulk and tail ESS. Logit and
  log-link count models add odds or rate ratios summarized over the
  exponentiated draws. Group-level SDs and correlations go in a random
  effects table with their grouping factor. Distributional parameters such
  as `sigma` and the priors have their own tables. Metrics cover
  observations, chains, draws, warmup, the sampler, divergent transitions,
  maximum tree depth hits, and Bayes R² when it is cheap to compute. LOO and
  WAIC are included only when the fit already stores them. Variables and
  term mappings work as for other models, and brms term names match
  `fixef()`. The draws are never published. Models fit by variational
  inference or optimization, multivariate brms models, and other rstanarm
  model types stop with an error.
* `publish()` accepts `brms::conditional_effects()` results and lists of
  ggplots. One plot publishes as itself, and several are combined into one
  figure with patchwork. bayesplot plots publish as figures, including
  `mcmc_pairs()` grids.

# framework 2.0.12

Published models describe the variables they were fit on, so embeds can
explain each coefficient term on hover. Matches framework-py 0.1.0.dev25 and
Framework for Stata 0.3.3.

Changes:

* Published models describe the variables they were fit on. Each model
  artifact lists its response, predictors, random-effects grouping factors,
  weights, and offsets, with labels, factor levels, reference levels, and
  summaries over the rows the model used. Each coefficient term names the
  variables and factor levels behind it. This covers `lm()`, `glm()`,
  `aov()`, `MASS::glm.nb()`, `MASS::polr()`, `nnet::multinom()`, lme4
  models, `survival::coxph()`, `survival::survreg()`, fixest models, and
  `mgcv::gam()`. Terms that can't be mapped with certainty are left out.

# framework 2.0.11

Fixes found in a review of the code changed since 2.0.0. Locked data stays
locked unless you pass `unlock = TRUE`, and a project's Cloud token goes only
to the server that issued it.

Behavior changes:

* `data_save()` and `data_add()` with `locked = FALSE` on locked data stop
  with an error unless `unlock = TRUE`. Before, saving the same contents
  with `locked = FALSE` removed the lock, and the next save could overwrite
  the data. `data_add()` takes `unlock`.
* Settings sections with YAML anchors (`default: &default`) are edited in
  place. When a file with anchors, aliases, or merge keys can't be edited in
  place, the edit stops with an error instead of rewriting the whole file.
  For other files, `upgrade()`'s plan says when a file will be regenerated.

Fixes:

Framework Cloud:

* A project's token goes only to the server that issued it. After
  `scaffold()` loaded one project's `.env`, a sync or publish for another
  project sent the first project's token and could write the first
  project's packages and data registry into the second. Now each project
  uses the token and server in its own `.env`. A token from another
  project's `.env` is never used, including in R processes started from the
  session, such as a Quarto render. `scaffold()` records the variables it
  set in `FW_DOTENV_LOADED` so those processes can tell them apart.
* `scaffold()` of a project without a `.env` removes the variables the last
  project's `.env` set. A project not linked to Framework Cloud no longer
  uses the server of the project `scaffold()` loaded before it.
* Framework Cloud calls read a project's token and server from the file its
  `dotenv_location` names, then from `.env` in the project root.
* A `.env` with a line that can't be parsed stops Framework Cloud calls with
  class `fw_dotenv_unreadable`. Before, the token was found by a plain line
  match that could miss `FW_CLOUD_URL` and pair the token with another
  server.
* `FW_PROJECT_TOKEN` set only in the environment (as in CI) with no
  `FW_CLOUD_URL` stops project calls with class `fw_project_server_missing`.
  Before, the token went to the server you last signed in to with
  `cloud_login()`. The error messages for a missing server now say where to
  set `FW_CLOUD_URL`, and no longer suggest a `url` argument that project
  functions don't take. A refused token's message no longer assumes the
  token came from `.env`.
* In a project linked to Framework Cloud, `skills_sync()`, `push_skills()`,
  and the skills part of `push_all()` use the project's server, as packages
  and the data registry do. Before, they used `FW_CLOUD_URL` or the server
  you last signed in to.
* `pull_skills()` falls back to the package skills only when Framework
  Cloud can't be reached or the project has no token. A refused token or a
  missing server stops with an error and changes nothing.
* `pull_skills()` updates a skill that matches the setup's version to a
  newer Cloud version instead of keeping it as locally edited.
* `setup()` with a project token writes the token to `.env` for bare
  projects too.
* `pull_all()`, `push_all()`, and `pull_skills()` read a 1.x project's
  `config.yml`. Before, such a project looked like it had no packages and
  `push_all(remove = TRUE)` could remove every package from Cloud. The
  packages part of `push_all()` now fails when the settings file is missing
  or can't be read.
* Errors for a missing or unclear Framework Cloud server print the message
  alone, without a backtrace through httr2.
* The `.env` reader trims spaces around keys and unquoted values, as the
  writer does, and drops a `#` comment that follows whitespace.
  `FW_CLOUD_URL = https://...` no longer reads as missing.

Data and outputs:

* `data_save(unlock = TRUE)` by file path to a locked catalog entry's file
  updates the entry and its record. Before, `data_read()` by name then
  failed with "Hash mismatch for locked data".
* `save_table()`, `save_figure()`, `save_model()`, `save_report()`,
  `save_notebook()`, and `load_model()` use a configured `outputs_<kind>`
  folder again in projects that count as sensitive only by inference: a
  `*_private_*` directory, or `project_type: project_sensitive`. Since 2.0.2
  they wrote to `outputs/private/<kind>`, and `load_model()` couldn't find
  existing models. Projects with `security: sensitive: true`, or with
  `outputs_private_<kind>` or `outputs_public_<kind>` set, still split
  private and public outputs.
* Output folders resolve from the project root, so `save_table()` and
  friends called from `notebooks/` without `scaffold()` no longer write to
  `notebooks/outputs/`.
* `make_notebook()` escapes quotes and backslashes in `title` and the
  author, so the front matter stays valid YAML.
* Functions in the `depends_on` of `cache_remember()` and `cache()` hash the
  same in every session. Before, an interactive session's source references
  changed the hash, and `cache_remember()` recomputed the value in each new
  session. Other values hash as before.

Projects, upgrade(), and adopt():

* A sensitive project with no private folders no longer gets a Claude Code
  guard that denies reading every file (`Read(//**)`). It gets no guard and
  a note saying to map its restricted folders to private keys in the
  settings.
* `adopt()` and `upgrade()` add `.gitignore` rules for private folders named
  in another case, such as `Data/Private/` or `PHI_Private/`, when git
  doesn't already ignore them. Git matches case on Linux, so the templates'
  `**/private/**` rule didn't cover them.
* `upgrade()` migrates inline connections in `settings.yml`, including the
  nested layout of 1.1.0 course and presentation projects, and writes
  `.framework/spec.json`. Before, it left those connections as they were and
  skipped `.framework/spec.json` with a "missing 'driver'" note on every
  run.
* New projects, `adopt()`, and `upgrade()` no longer add `.Rprofile` to
  `.gitignore` in projects that use renv, because `.Rprofile` holds renv's
  activation hook. When `.gitignore` already ignores `.Rprofile`, `upgrade()`
  says so in its plan.
* When project creation or `upgrade()` writes `.claude/settings.json` for a
  sensitive project, it says that Claude Code's sandbox needs macOS, Linux,
  or WSL on Windows.
* `quarto_regenerate(overwrite = TRUE)` leaves an unchanged file alone
  instead of rewriting it with a new date.
* `upgrade()` reports an empty or comment-only `settings.yml` as such
  instead of saying it couldn't be read as YAML.

# framework 2.0.10

Every project linked to Framework Cloud records its server, so it never
uses the wrong one. Matches framework-py 0.1.0.dev24, fw 0.6.5, and
Framework for Stata 0.3.2.

Changes:

* Linking a project to Framework Cloud writes `FW_CLOUD_URL` next to the new
  `FW_PROJECT_TOKEN` in `.env`: the server that issued the token. An empty or
  different `FW_CLOUD_URL` line is replaced, and a commented placeholder is
  filled. This covers `new()`, `new_project()`, `setup()`, `adopt()`, and
  `cloud_register()`.
* A project whose `.env` has `FW_PROJECT_TOKEN` but no `FW_CLOUD_URL` no
  longer uses the server you last logged in to. Project calls stop with class
  `fw_project_server_missing` unless the `url` argument or the
  `FW_CLOUD_URL` environment variable names a server.

# framework 2.0.9

Framework never talks to framework.pub unless you choose it, and data is
unlocked unless you lock it. Matches framework-py 0.1.0.dev23, fw 0.6.4, and
Framework for Stata 0.3.1.

Changes:

* Cloud functions find the server in this order: the `url` argument,
  `FW_CLOUD_URL` in the project's `.env`, the `FW_CLOUD_URL` environment
  variable, then the server you signed in to with `cloud_login()`. With none
  of these, they stop and say how to choose one. Only `cloud_login()` still
  offers framework.pub, and it asks first. Before, a project without
  `FW_CLOUD_URL` used framework.pub even after you signed in to another
  server.
* `data_save()` and `data_add()` save data unlocked by default. Saving new
  contents over locked data is an error; `unlock = TRUE` overrides it.

Fixes:

* `data_save()` no longer changes locked data. New contents for a data
  catalog entry with `locked: true`, or for a file saved with
  `locked = TRUE`, stop with an error before the file is written. The same
  contents save as before. `unlock = TRUE` replaces locked data on purpose.
  Before, `data_save()` replaced locked data with a warning, and a save by
  path replaced a locked catalog entry's file without one.
* `save_table()`, `save_model()`, and `cache()` never overwrite locked data.
* `new_project()`'s warning for an unknown type offline says what it builds:
  a bare layout with starter files and the folders from your global
  settings, but no Quarto or skills.

# framework 2.0.8

Package lists can hold Stata packages, for Framework for Stata's
`fw_packages`, and the scaffold settings name a Stata graph scheme and a
matplotlib style. Matches framework-py 0.1.0.dev22, fw 0.6.3, and Framework
for Stata 0.3.0.

Changes:

* The spec schemas take `ssc` and `net` package sources, a `url` for `net`
  packages, and `packages.project_ado`, which installs Stata packages into
  `ado/plus` in the project folder.
* `scaffold.stata_scheme` and `scaffold.matplotlib_style` name the graph
  scheme Framework for Stata's `fw_scaffold` sets and the matplotlib style
  framework-py's `scaffold()` applies, when `set_theme_on_scaffold` is on.
* Four Stata package sets: `stata-tables`, `stata-fixed-effects`,
  `stata-graphs`, and `stata-data-tools`. R's `package_sets_list()` lists
  only R sets, as before.
* `scaffold()` sources the functions folder named in the settings'
  `directories`, and still reads the older `options.functions_dir`.
* An unknown skill or package set lists the sets available offline and says
  other sets need Framework Cloud.

# framework 2.0.7

The bundled skills are shorter, state only widely agreed practice, and phrase
Framework's conventions as preferences. Matches framework-py 0.1.0.dev21 and
fw 0.6.2.

Changes:

* `ggplot2-figures` replaces `ggplot2-exploring` and `ggplot2-publishing`. It
  covers chart choice, accuracy, titles and labels, color, themes, and saving.
  Titles follow the venue's style, and a shared theme is optional.
* Caching, database queries, and publishing each have their own skill:
  `framework-cache`, `framework-databases`, and `framework-publishing`. The
  `framework-extras` skill set offers them together.
* The Framework skills say to leave existing code as it is unless the user
  asks for a change, and to ask before a database statement that changes data.
* `framework-sensitive-data` describes the private and public folders and the
  checks Framework runs.
* AGENTS.md states the conventions without capitals, and lists the two
  questions to ask first: before changing a database, and before publishing
  anything public.

# framework 2.0.6

A skill that git checked out with CRLF line endings on Windows no longer
looks locally edited, and skill pushes name the project. Matches
framework-py 0.1.0.dev20 and fw 0.6.1.

Fixes:

* Skill hashes treat a text file with CRLF line endings as its LF twin. A
  skill that git checked out with CRLF on Windows (`core.autocrlf`) no
  longer looks locally edited, so `pull_all()` updates it and `push_all()`
  doesn't push it. A file with a NUL byte is binary and still hashes as
  stored. Hashes of LF files are unchanged, so existing
  `.framework/skills.lock.json` files stay valid. Matches framework-py, fw,
  and Framework Cloud.
* `push_skills()` and `push_all()` name the project when they push a skill,
  so Framework Cloud lists a pushed copy of a built-in skill in the
  project's setup and the next `pull_all()` keeps it.
* "Data registry pushed" carries the ✓ the other parts have.
* `db_execute_file()` on SQL Server stops at a failing statement that
  follows another in the same batch, and rolls the file back, instead of
  committing it.
* On Windows, a leading `~` in a Projects folder and the legacy token path
  mean `USERPROFILE`, as in fw and framework-py, instead of R's Documents
  folder.

# framework 2.0.5

One call syncs everything with Framework Cloud: `pull_all()` and
`push_all()` replace `pull_setup()` and `push_setup()` and cover packages,
skills, and the data registry. Matches framework-py 0.1.0.dev19 and fw
0.6.0.

Behavior changes:

* `pull_all()` and `push_all()` replace `pull_setup()` and `push_setup()`,
  and sync everything at once: packages, skills, and the data registry.
  `pull_all()` lists every change, grouped by part (Packages, Skills, Data
  registry), asks `Apply these changes? [y/n]` once, and applies each part.
  `push_all()` previews each part with Cloud, lists the changes with what
  each affects, asks `Push these changes? [y/n]` once, and pushes the
  package list, edited tracked skills, and the data registry. Local edits
  win unless `overwrite = TRUE`; entries only on Cloud stay unless
  `remove = TRUE`. A part that changed on Cloud since the last pull stops
  with "Pull first: pull_all()" unless `force = TRUE`. When one part fails,
  the others still apply, and the error names which parts were applied and
  which weren't. Edited skills need `cloud_login()` only when there are
  some. Without a console, both need `confirm = TRUE` or `dry_run = TRUE`.
  `pull_skills()` / `push_skills()` and `pull_data_registry()` /
  `push_data_registry()` still sync one part. Lock files are unchanged.
  Matches framework-py's `pull_all()` / `push_all()` and `fw pull` /
  `fw push`.

Fixes:

* `pull_data_registry()` adds an entry whose top group isn't in the data
  section yet, as in a new project's empty `data: []`, instead of failing
  with "node stack overflow".

# framework 2.0.4

Data registry sync with Framework Cloud: `pull_data_registry()` and
`push_data_registry()` keep a project's data catalog in step with Cloud, and
specs and layers take a `data` section. Matches framework-py 0.1.0.dev18 and
fw 0.5.1.

New features:

* `pull_data_registry()` and `push_data_registry()` keep a project's data
  registry, the catalog in the settings' `data` section, in step with
  Framework Cloud. Only definitions move: names, paths, types, delimiters,
  the locked and private flags, descriptions, and Stata names. Data files
  never do, and file hashes stay in framework.db. `pull_data_registry()`
  reads `GET /api/v1/projects/data` with the project token, lists entries to
  add, entries that differ (naming the fields that differ), and entries only
  in the project, then asks `Apply these changes? [y/n]`. It writes the new
  entries into the data section, inline or in its split file, editing only
  the fields that change, so comments in the data section stay. Local
  entries are never removed, and local definitions win unless
  `overwrite = TRUE`. `push_data_registry()` previews through
  `POST /api/v1/projects/data` with `dry_run` and asks
  `Push these changes? [y/n]`. Entries only on Cloud stay unless
  `remove = TRUE`. A stale revision in `.framework/data.lock.json` stops it
  with "Pull first" unless `force = TRUE`. Both need `confirm = TRUE` or
  `dry_run = TRUE` without a console. Matches framework-py's functions and
  `fw data pull` / `fw data push`.

* Specs and layers take a `data` section: dot-notation catalog names mapped
  to entries (`path`, and optionally `type`, `delimiter`, `locked`,
  `private`, `description`, and `stata_names`). Each entry is replaced whole
  when a later layer sets it, and `null` removes it. Project creation writes
  the entries nested into the settings' data catalog. `spec_check()`
  refuses paths outside the project, unknown types and fields, and a name
  that is also a group of other names.

# framework 2.0.3

Project setup sync with Framework Cloud: pull and push a project's skills,
and its packages and skills together. Matches framework-py 0.1.0.dev16 and
fw 0.5.0.

New features:

* `pull_skills()` brings a project's skills up to date with its setup on
  Framework Cloud. It reads the project's current skill list with its project
  token (`GET /api/v1/projects/pull`), so changes made with Edit project
  arrive. Missing skills are added. Unedited skills get their latest
  versions: Framework's from the package, and Cloud skills from Cloud (the
  latest Cloud versions need `cloud_login()`; otherwise the setup's versions
  are used). Locally edited skills are kept and listed;
  `overwrite = TRUE` replaces them, after backing them up to
  `.framework/skills-backups/`. Skills no longer in the setup are listed,
  never deleted. The Skills table in `AGENTS.md` is refreshed. It prints
  `Skills: 2 added, 3 updated, 5 up to date, 1 locally edited (kept)` and
  returns the result as a list. Offline, or without a project token, it uses
  the package skills for the project's type and says so. `dry_run = TRUE`
  writes nothing. Matches framework-py's `pull_skills()` and
  `fw skills pull`.
* `push_skills()` sends locally edited skills to Cloud as new versions of
  your own skills, through `skills_sync()`. It warns what each new version
  replaces and asks `Continue? [y/n]`; without a console it needs
  `confirm = TRUE`. A skill that changed on Cloud since the last pull is
  refused with "Pull first" unless `force = TRUE`. Edited built-in skills are
  saved as your own copy. Matches framework-py's `push_skills()` and
  `fw skills push`.
* `pull_setup()` and `push_setup()` keep a project's setup, its packages
  and skills, in step with Framework Cloud. `pull_setup()` reads
  `GET /api/v1/projects/setup` with the project token, lists packages to
  add, packages whose settings differ, packages only in the project, and
  skills to add, update, or keep, then asks `Apply these changes? [y/n]`.
  It adds and installs the new packages (with renv when the project uses
  it) and runs `pull_skills()`. Local packages are never removed, and local
  settings win unless `overwrite = TRUE`. `push_setup()` previews its change
  through `POST /api/v1/projects/setup/packages` with `dry_run`, warns that
  new setups, zips, and Update on GitHub will use it, and asks
  `Push these changes? [y/n]`. Packages only on Cloud stay unless
  `remove = TRUE`. When Cloud's setup changed since the revision in
  `.framework/setup.lock.json`, it stops with "Pull first" unless
  `force = TRUE`. It then runs `push_skills()`. Both need `confirm = TRUE`
  or `dry_run = TRUE` without a console. Matches framework-py's functions
  and `fw setup pull` / `fw setup push`.

Behavior changes:

* `ai_skills_update()` is now `pull_skills()`: it uses the project's Cloud
  setup when it can, installs into the assistants' skills folders, and
  returns `pull_skills()`'s list instead of a character vector with a
  `status` attribute.

Fixes:

* `push_skills()` saves an edited built-in skill that Cloud never published
  as a new skill of your own, instead of failing.
* Signed out, `pull_skills()` keeps a newer version that `push_skills()`
  pushed, instead of replacing it with the setup's older one.
* `pull_setup()` and `push_setup()` explain a refused project token (check
  `FW_PROJECT_TOKEN` in `.env`) and a setup Cloud refuses (422), and change
  nothing.
* `pull_setup()` reports a pinned package version that fails to install,
  instead of counting the older installed version as up to date.
* Run through `fw setup push`, the "Pull first" advice names
  `fw setup pull` and `--force` (fw 0.5.0).

# framework 2.0.2

Fixes and features from adopting and upgrading real projects, and an explicit
location for new projects. Matches framework-py 0.1.0.dev15 and fw 0.4.9.

Behavior changes:

* The location of a new project is always explicit. `setup("fw_...")`,
  `new_project(key = ...)`, and `new_project()` no longer suggest
  `~/projects/<name>`, and `setup()` no longer creates the project there
  silently when not interactive. With no `location`, an interactive session
  shows the folder it would create in the current directory and asks
  `Create the project here (<path>)? [y/n]`. Enter or `y` uses it. `n` asks
  `Where should the project go? Leave blank to use the current directory
  (<dir>): `; the project folder goes inside the folder typed, unless that
  path already ends in the project's name. With a Projects folder set in
  Framework Cloud Settings (`defaults.projects_dir` in your settings), the
  offer is a folder there instead: `Create the project in <path>? [y/n]`,
  creating the Projects folder if needed. `setup("fw_...")` and
  `new(key = ...)` first use the project owner's Projects folder, which
  Framework Cloud sends with the project. A non-interactive session stops
  and asks for `location =`; it never uses the Projects folder. Both print
  the absolute path before creating the project and `Project ready at <path>`
  after.
* The check before publishing matches folder names, not file names: a path
  is private when one of its folders is named `private` or ends in
  `_private`, as the `.gitignore` templates ignore, or when it is under a
  settings folder whose key contains `private` and not `public`
  (`outputs_private_tables`). File names such as
  `01-private-and-public-data.qmd` no longer count, nor do folders named only
  like confidential or sensitive. The warning says "file(s) to upload are in
  private folders". A notebook reads private data only when its code quotes
  a path with a private folder or a catalog name whose entry is private, not
  a settings key or a string such as `"private|public"`.
* `quarto_regenerate()` no longer replaces your Quarto configuration. By
  default it creates missing files and, in an existing file, adds only the
  keys Framework needs that it lacks (`project:`, `type:`, `output-dir:`, or a
  `format:` when there is none), keeping your theme, `execute:`, and comments.
  Per-folder `_quarto.yml` files from older projects are kept and listed.
  `overwrite = TRUE` replaces the files and, with backups on, removes the
  per-folder files; with `backup = FALSE` it never removes a file (it used to
  delete them even then). Backups go to `.framework/backups/<timestamp>/`,
  which git ignores, instead of `.quarto_backups/`, and `dry_run = TRUE`
  reports what would change. The `.gitignore` templates ignore
  `.quarto_backups/` for backups made by earlier versions.
* `db_connect()` and `db_query()`'s `read_only = TRUE` opens a SQLite or
  DuckDB file read-only for one call. A call can add read-only but never
  remove it: `read_only = FALSE` on a connection with `read_only: true` in its
  settings is an error. A job that rebuilds such a database uses a second
  connection entry for the same file.
* In `cache_remember()` and `cache()`'s `depends_on` list, a named element is
  a value, so `list("inputs.final.bp_long", formula = f)` tracks the data and
  the formula. The out-of-date message names what changed:
  "inputs.final.bp_long and formula changed", or "dependency 3 (a value)
  changed" for a value without a name.

Sensitive data:

* Projects with `project_type: project_sensitive` count as sensitive even
  without a `security:` block, as projects made before Framework 2 have. The
  type wins over `security: sensitive: false`. Without a `security:` block, an
  `inputs_private_*` or `outputs_private_*` folder also counts. `bootstrap()`
  warns and `status()` says so when the type and the setting disagree;
  `upgrade()` adds the block.
* `git_security_audit()`'s history check fails on data files (by extension:
  csv, rds, xlsx, and the rest) committed outside private folders when they
  sit in an inputs folder (configured, or a folder named `inputs`) or their
  header has identifier-like columns. It reads renames and copies too, and a
  new `reason` column says why each file is listed. Patient CSVs committed
  under `inputs/intermediate` in a standard project passed before.
* `git_security_audit()`'s orphaned-file check counts every folder in the
  settings as known, `extra_directories` and `render_dirs` included, skips
  hidden folders, and by default leaves out `.json`, `.txt`, and `.xml` files
  (cohort definitions, manifests, schemas); pass `extensions` to scan them.
  The summary lists orphans by folder. Adopted and course projects went from
  26 to 807 warnings to a useful few.

Fixes:

* `show_table()` with `digits` keeps no decimals in a column of whole numbers
  stored as doubles, such as counts (`12`, not `12.0`).
* A `layout: site-root` folder counts versions per slug: publishing another
  slug there replaces the site, starts again at version 1, and the message
  names the slug it replaced. It never writes a notebook source (`.qmd`,
  `.Rmd`, `.ipynb`), only rendered output.
* `publish_notebook()` publishes only the rendered page: the HTML and its
  own `_files` folder, or the HTML alone for a self-contained render. It no
  longer copies folders such as `outputs/` that Quarto mirrors into the
  render folder.
* `db_execute()`, `db_transaction()`, `db_execute_file()`, and
  `db_copy_from()` refuse a read-only connection with one message that says
  whether the mode came from its settings or from `read_only = TRUE` in the
  call.
* Registering a new bare project on Framework Cloud writes its project token
  to `.env`, as for every other type, so the folder is linked to the Cloud
  project.
* `ai_regenerate_context()` in a project without an AI context file (an
  adopted project with AI off) says how to create one with
  `ai_generate_context()`.
* `scaffold()` and `package_add()` install from the cloud CRAN mirror
  (`https://cloud.r-project.org`) when no CRAN mirror is set, as under
  `Rscript`, instead of stopping with "trying to use CRAN without setting a
  mirror". A mirror you set is kept, and the option is restored afterwards.
* `git_security_audit()`'s history check works on Windows. Its `git log`
  format had a `|`, which `cmd` read as a pipe, so it found nothing there.

Adopting and upgrading projects:

* A `config.yml` makes a folder a Framework project only when it has Framework
  keys (`project_type`, `project_name`, `directories`, or 1.x `options:`
  folder keys or package list) in `default:` or at the top level. A project's
  own `config.yml`, such as the config package's, no longer stops `adopt()` or
  makes Framework treat the folder as a project.
* `adopt()` on a folder that is already a Framework project points to
  `upgrade()`.
* `adopt()` and `structure_import()` no longer follow symbolic links to
  folders, so the same tree maps the same way in R, Python, and fw.
* Setting a folder to "(other folder)" in `adopt()`'s review numbers its key
  (`_2`, `_3`) when another folder has it, rather than replacing that folder.
* `adopt()` adopts a folder with no subfolders, such as a single
  `analysis.qmd`, with no folders in `settings.yml`, rather than stopping with
  "No folders found to map".
* `adopt()` no longer proposes Framework's `settings/` folder, Quarto's
  `*_files/` and `*_cache/` render folders, `_site/`, or `_book/` as project
  folders, and maps `outputs/notebooks` and `outputs/docs` to `render_dirs`.
  Skip entries in `inst/adopt/rules.json` take `*` globs.
* `adopt()` infers the project type instead of always writing `bare`: `course`
  when the folder has course folders (`slides/`, `modules/`, `assignments/`,
  `readings/`), `project_sensitive` when it has the private and public layout
  (`inputs/private/raw/`, `outputs/public/figures/`), `project` when any
  folder maps to a Framework directory, and `bare` otherwise. The shared rules
  map the private and public input and output folders and the course folders
  (`data`, `slides`, `assignments`, `course_docs`, `readings`, and `modules`
  as notebooks), and a folder inside a mapped folder gets no key of its own.
* `adopt()` takes `sensitive = TRUE` and `type`, so a non-interactive adopt
  (and `fw adopt`) can mark a project as holding sensitive data or choose its
  type. Without them, when folders look private, it says how to turn sensitive
  data on. It returns the type with the folders.
* `adopt()` turns git on in the settings and spec when the folder is a git
  repository, as framework-py does.
* `adopt()` merges the `.gitignore` rules its spec records into the folder's
  `.gitignore`: `.env`, `framework.db`, private folders, and Quarto's
  `/.quarto/` and `**/*.quarto_ipynb` lines, plus each folder that looks
  private. It appends missing rules in one block and never removes a line,
  leaves out a rule that would ignore files git tracks, and records the
  resulting `.gitignore` in `spec.json`. Before, `framework.db` from
  `scaffold()` showed up as untracked.
* New `cloud_register()` creates the Cloud project for a local project from
  its `.framework/spec.json` in one request, at the slug you give or one made
  from its name, and links the folder (`FW_PROJECT_TOKEN` and `FW_CLOUD_URL`
  in `.env`). Framework Cloud stores the spec as the project's only layer, so
  the Cloud project describes the folder as it is, and an adopted project is
  marked as adopted. When you already have a project with that slug, it
  offers to link to it instead; a slug held by a project in your Trash can't
  be reused. `dry_run = TRUE` prints the request. `adopt(cloud = TRUE)`, or
  saying yes to its offer, calls it. Before, `adopt()` registered a name-only
  project and dropped its token, leaving a Cloud project the folder couldn't
  link to.
* `ai_skills_update()` updates a skill installed before
  `.framework/skills.lock.json` existed when its `SKILL.md` matches any
  version the package has shipped (recorded in
  `inst/templates/skill-history.json`), instead of keeping it as "locally
  edited" forever. A skill with real local edits is still kept.
* New `upgrade()` brings a project made by an older Framework to the current
  layout. It prints a plan by default; `dry_run = FALSE` backs up every file
  it rewrites to `.framework/backups/<timestamp>/` (which git ignores) and
  applies it, and running it again changes nothing. It renames a 1.x
  `config.yml` to `settings.yml`, adds `tools:` and `security:` (`sensitive:
  true` for `project_sensitive` projects and the private layout), rewrites the
  old connection layouts as `default_database` and `databases`, writes or
  refreshes `.framework/spec.json` (so `fw project push-spec` and
  `cloud_register()` work), appends missing `.gitignore` rules without
  removing any, makes AGENTS.md canonical with CLAUDE.md a pointer and
  regenerates its marked sections, adds the Claude Code guards to sensitive
  projects, updates skills from older releases, and adds missing Quarto files
  without replacing custom Quarto config. Keys outside `default:`, passwords
  written into settings (by key, never by value), edited skills, and
  per-folder Quarto projects are reported, not changed.
* `upgrade()` on a sensitive project with no Framework skills installs
  `framework-sensitive-data` in the skills folder its assistants read
  (`.claude/skills` when none is set). Other projects without skills get a
  note pointing to `ai_skills_update()`.
* Every `.framework/spec.json` R writes (`project_create()`, `adopt()`,
  `upgrade()`) holds only what `spec.v1` allows and is checked against it
  before it is written, so Framework Cloud no longer refuses it (HTTP 422) on
  `fw project link --create` or `push-spec`. `upgrade()` no longer writes
  `source.upgraded_from` or old scaffold options such as `positron` (`positron:
  yes` becomes `ide: positron` when no IDE is set), and drops both from a spec
  an earlier `upgrade()` wrote. `cloud_register()` stops before sending a spec
  that doesn't match and says to run `upgrade()`.
* `git_security_audit()`'s connection-secrets check and `upgrade()` follow
  Framework Cloud's rule for credentials: on a key named like a password,
  secret, token, access key, API key, private key, or credential,
  `env("NAME")` and `env("NAME", "")` (single or double quotes) pass, and
  `env("NAME", "value")` counts as a written-out secret. `upgrade()` writes
  such a value into the spec as `env("NAME")`, keeping its variable.
* `upgrade()` takes `type`, so `upgrade(type = "project_sensitive")` makes a
  project sensitive in one pass: it sets the type and `security: sensitive:
  true`, adds the private and public folders of that layout the project lacks
  (folders it has keep their keys and paths), and adds the sensitive
  `.gitignore` rules, agent guards, and skill. When a project becomes
  sensitive, by `type` or by hand since the last `upgrade()`, the plan says
  that `save_table()`, `save_figure()`, `save_model()`, and `save_report()`
  now write to `outputs/private/...`, and lists data and render folders that
  aren't private. AGENTS.md's regenerated sections describe the upgraded
  settings in the same pass, so a second `upgrade()` changes nothing.
* A fresh checkout of a sensitive project has no private folders, since git
  ignores them, and saving into one failed. `scaffold()` now creates the
  settings' private folders (`directories` keys with `private`, inside the
  project), and `data_save()` creates a missing folder that the settings name
  or that is inside one, without `force = TRUE`. `save_table()`,
  `save_figure()`, `save_model()`, and `save_report()` already created
  theirs. Tracked `.gitkeep` files in private folders are no longer needed.
* `git_security_audit()` false positives from adopting real projects:
  - The private-data-exposure check no longer counts placeholders that keep a
    folder in git: an empty `.gitkeep` or `.keep`, or a `.gitignore` of at
    most 4 KB.
  - The gitignore-coverage check asks git (`git check-ignore --no-index`) in a
    git repository instead of matching `.gitignore` patterns itself, so rules
    such as `inputs/**` with `!inputs/*/` count as git reads them.
  - Files someone has reviewed can be listed under `security: reviewed:` in the
    settings (paths, folders, or globs such as `"**/*_synthetic_*.csv"`). The
    history, private-data-exposure, and identifier-column checks report them
    as reviewed (`findings$reviewed`, and REVIEWED in the printed report)
    instead of failing.
* `upgrade()` refreshes the spec's `author` and its copy of `.gitignore`
  (`git.gitignore_content`) when they no longer match the settings and the
  file, and updates Framework skills in `.agents/skills` as well as the
  assistants' folders. A second copy of a skill (`.agents/skills` beside
  `.claude/skills`) is no longer kept as "edited" once the first is updated.
* When `upgrade()` keeps a written-out connection password out of the spec,
  it refers to it by the variable the project already uses: a name in `.env`
  (preferring the one that holds the value, compared without printing it),
  `.env.example`, or the code, that fits the key and names the connection.
  Only when none does it makes one from the connection's name. The plan names
  the variable, says where it came from, and tells you to set it in `.env`
  and refer to it in the settings.
* `upgrade(move_settings = TRUE)` moves top-level settings keys that no
  environment reads (`ehr_source:` beside `default:`) into
  `settings/<key>.yml`, with their text and comments, and names each file
  under `default:`, so `settings_read()` and `settings()` read them and the
  warning on every `scaffold()` stops. Without it, the plan says the option
  exists.
* `upgrade()`'s Claude Code guard (`.claude/settings.json`) covers every
  private folder: those with a `private` or `*_private` segment, those whose
  key marks them private (`inputs_private_raw: inputs/raw`), and private
  render folders (`render_dirs: notebooks: outputs/private/notebooks`). A
  sensitive project gets it whatever its AI settings, and the plan says so
  when AI is off or Claude isn't among the assistants, and when the settings
  name no private folder to guard. The plan warns when git ignores
  `.claude/`, since the guard and skills then stay on one computer.
  `project_create()` uses the same rule for its guards and AGENTS.md notice.
* `upgrade()` and `adopt()` no longer append negations (`!/inputs/**/README.md`)
  to a `.gitignore` that already has rules: after the project's own rules
  they won, and could make README files in ignored data folders committable.
  They are reported instead. A new or empty `.gitignore` still gets the whole
  template.
* `adopt()` sets `tools: quarto: true` when the folder has a `_quarto.yml`
  or a `.qmd` file at most three folders deep, not only a `_quarto.yml` at
  the root, so a Quarto project in `notebooks/` or loose `.qmd` files count.
* In a sensitive `adopt()`, the plan lists mapped folders that may hold
  restricted data but aren't private (data, exports, reports, results, and
  `inputs_*`/`outputs_*` folders), an interactive review asks about each,
  and the new `private` argument marks folders private in a non-interactive
  adopt: each keeps its path under a private key (`outputs_reports` becomes
  `outputs_private_reports`, `data-files` becomes
  `inputs_private_data_files`) and is added to `.gitignore`. `adopt()` no
  longer writes a stray `//` rule when every private-looking folder is
  already ignored.

# framework 2.0.1

Fixes and features found by porting real R projects to Python and Stata, so
the three languages behave the same.

Behavior changes:

* `data_read()` trims leading and trailing whitespace from CSV and TSV values
  and column names (`trim_ws = TRUE`), as `readr::read_csv()` does. A padded
  value such as `"   1"` now reads as a number. Pass `trim_ws = FALSE` for the
  old behavior.
* `project_sensitive` projects turn on the `data_security` and
  `check_sensitive_dirs` git hooks by default, and the pre-commit hook is
  installed after the initial commit.

New functions and arguments:

* `project_path()` builds an absolute path from the project root, like
  `here::here()`, from any folder in the project.
* `load_model()` reads back a model `save_model()` saved. `save_model(public =
  TRUE)` warns when the model holds data rows.
* `show_table()` prints a data frame as a Markdown table in Quarto and Jupyter.
* `db_execute_file()` runs a SQL file, `db_copy_from()` loads a CSV into an
  existing table, and `db_connect()` and `db_query()` take `read_only` to
  override the connection's setting for SQLite and DuckDB.
* `cache_remember()` and `cache()` take `depends_on`: catalog names, files,
  folders, or values. The entry is recomputed when any of them changes, and
  the record is shared with framework-py.
* `data_info(columns = TRUE)` summarizes column names, types, and missing
  counts without showing any values.
* `save_figure()` takes several formats at once, and adds `eps` and `emf`
  (through devEMF).
* `make_notebook()` and its wrappers take `title`, for acronyms in lowercase
  file names.
* Folder publishing destinations take `layout: site-root`, which keeps only the
  latest publish at the folder's root, for a deck or site on GitHub Pages.

Sensitive data:

* `publish()`, `publish_notebook()`, and `publish_data()` ask for confirmation
  before publishing a notebook or an object from a `security: sensitive: true`
  project, and a notebook in any project that reads private data.
* In a sensitive project, `save_table()`, `save_figure()`, and `save_model()`
  with `public = TRUE` warn when the session has read private data.
* `data_save()` warns about identifier-like columns (date of birth, ZIP code,
  SSN, record number, names) saved outside a private folder.
* The `check_sensitive_dirs` hook skips Framework's own skills.
* `git_security_audit()` reports each file once, lists folders outside the
  project instead of checking them, and adds three
  checks: `published_outputs` (folder publishing destinations git doesn't
  ignore), `connection_secrets` (passwords and tokens written into connection
  settings), and `identifier_columns` (tracked data with identifier-like
  columns). New projects add their folder publishing destinations to
  `.gitignore`.

Fixes:

* `data_save()` warns when it replaces locked data with different contents.
* `data_read()` names a missing file by its path from the project root and
  says where it looked.
* Settings warn once about keys outside the environment sections, which are
  ignored.
* `package_add()` refreshes the package list in AGENTS.md.
* `save_figure()`, `save_table()`, and `save_model()` create the subfolders a
  `name` with `/` names.
* `publish_data()`'s message shows the normalized slug, and `publish_dir()`
  keeps the folder part of `dest` in the slug.

# framework 2.0.0

Framework 2.0 works with Framework Cloud (framework.pub or a self-hosted
server). The main changes since 1.1.0:

* `cloud_login()` signs in from the browser. `new()` and `new_project()` build
  projects from your Cloud defaults and blueprints, and `setup()` sets up a
  project created in Cloud.
* Projects are built from layers: a structure, then tools such as Quarto,
  Jupyter, targets, and renv, then package and skill sets. 26 package sets
  ship with the package, and `package_set_add()` adds one to an existing
  project.
* `publish()` publishes tables, models, figures, and notebooks to Cloud, a
  folder, S3, or GitHub Pages. Publishing again adds a version at the same
  link.
* Every project gets an AGENTS.md and agent skills, and `skills_sync()` keeps
  skills in step with Cloud.

The local GUI is retired. `gui()` now only warns and points to Framework
Cloud, and plumber is no longer a suggested package. `setup()` takes a Cloud
project token; with none, it creates the global settings file.

Other changes in this release:

* Package sets: 24 more, and `package_set_add()` adds one to an existing
  project.
* `read_only: true` opens a SQLite connection read-only, including a file
  without write permission. `db_execute()` and `db_transaction()` refuse
  read-only connections.
* `publish_data()`, `publish_dir()`, and `publish_list()` follow
  `publish.default` and `publish.destinations`, and take `to`. A relative
  folder destination `path:` starts at the project root.
* `publish_notebook()` takes `title` and `description`. Titles default to the
  document's YAML title.
* `data_save()` never writes relative to the working directory:
  `"inputs.final.x.csv"` is the catalog name `inputs.final.x` saved as CSV, and
  relative paths start at the project root. `data_verify()` accepts a path.
* `data_add()` names files in every configured inputs folder, so
  `inputs/private/raw/x.csv` becomes `inputs.private.raw.x`.
* `make_*()` resolve `dir` from the project root, give new notebooks a
  readable title, and say "presentation" for presentations.
* `adopt()` writes connections in the layout `db_connect()` reads.
* Git hooks refuse a project nested inside another repository, and
  `git_status()` and `status()` say when they report an enclosing repository.
* `cache` `expire_after` accepts minutes and seconds.
* The security audit's orphan scan respects `.gitignore`.
* Sensitive projects render to `outputs/private/notebooks` by default, and
  course projects gitignore `rendered/`.
* `bootstrap()` leaves output folders lazy and lists only the `.env` variables
  the settings use. `project_list()` marks missing project folders.
* Fixes: `packages_status()` works with renv off; `ai_skills_update()` reports
  what it did; `ai_regenerate_context()` keeps blank lines; new `scaffold.R`
  files don't set the theme and seed twice; the login advice is the same
  everywhere; the README matches the real API.
* Settings writes change only the section they edit. `data_save()` and
  `data_add()` in a project with the catalog in settings.yml no longer drop
  comments, collapse `[claude]` to `claude`, or turn `true` into `yes`, and
  whole-file writes use `true`/`false` and keep one-item lists as lists.
* `data_save()` records a path relative to the project root, so
  `"./x/y.csv"` and `"x/y.csv"` are one record and `data_verify()` finds it.
* `publish_data()` to a folder, GitHub, or Cloud keeps the folder part of
  `dest` in the slug (`"tables/demo.csv"` publishes as `tables-demo`) and
  says which slug it used.
* New notebook titles use sentence case: `"setup-and-settings"` becomes
  "Setup and settings".
* The .gitignore templates hold Quarto's own `/.quarto/` and
  `**/*.quarto_ipynb` lines, so a first render leaves .gitignore unchanged.
* A project created inside an existing git repository is left to it: no
  `git init` and no initial commit. In such a project, `status()` reports
  "Commits touching this project".
* Windows: git hooks, `bootstrap()`, and GitHub Pages publishing work with an
  MSYS or Cygwin git; `data_add()`, `publish_dir()`, and S3 folder uploads
  handle backslash paths; the sensitive-folder hook and the orphan scan
  read `git check-ignore` correctly; temporary and macOS system folders are
  recognized on every platform; `config_sync()` no longer recopies files.

# framework 1.9.0.9004

* The guides cover 2.0: install from GitHub until 2.0 reaches CRAN.
  Framework 1.1 stays on CRAN.

# framework 1.9.0.9003

* Framework Cloud calls go to `/api/v1` only. The server no longer serves
  `/api/v2`.
* R writes only its own `cloud.yml`, and the newest sign-in sets the server.
* Cloud interop fixes from the 2026-11-05 audit.

# framework 1.9.0.9002

* `new()` makes a Standard Project (`type = "project"`) by default when
  you are not signed in, as `new_project()` does. Its menu lists the
  Standard Project first. Pass `type = "bare"` for a bare project.
* Skill sync retains executable-mode metadata on Windows. Canonical skill
  checkouts preserve LF line endings for stable source hashes.

# framework 1.9.0.9001

* `skills_sync()` synchronizes full skill directories with Cloud. Private forks
  retain exact canonical ancestry. Conflicts stop sync and explicit resolution
  retains local backups. Package updates preserve locally edited skills.
* Published tables, models, and plots include structured representations for
  Cloud readers. Artifacts can be attached to collections and reports.


* With the Quarto tool off, `make_notebook()` makes Jupyter notebooks (an
  `.ipynb` for the R kernel) when the Jupyter tool is on, R Markdown when
  rmarkdown is installed, and plain scripts otherwise. `type = "jupyter"`
  and `.ipynb` names work in any project. Creating a project with the
  Jupyter tool offers to register the R kernel (`IRkernel::installspec()`)
  in interactive sessions and prints the command otherwise
* `new()` and `new_project()` build projects the same way framework.pub
  does: the user's settings, the structure, then tools and sets, resolved
  into one spec. New `tools`, `package_sets`, and `skill_sets` arguments
  turn on tools (a tool's requirements are added, with a message) and add
  Framework's sets, for example
  `new_project("study", "~/study", tools = "targets", package_sets = "tidyverse-analysis")`.
  Any lowercase id works as `type`. Extra arguments are ignored with a
  warning
* Every new project's AGENTS.md is the full guide generated from its
  settings, including projects from framework.pub, which used to get a
  short stub. The skills table lists the skills actually installed, and
  sensitive projects name the folders agents must not read
* Projects created from layers (framework.pub and
  `project_create_from_layers()`) follow the spec's settings instead of its
  type name. `settings_layout` picks split or single settings files,
  `core_files: false` skips the starter files and `.env`, and
  `tools.quarto` decides whether Quarto configuration is written.
  `tools.renv` turns on renv, with `packages.use_renv` as its older name.
  Any lowercase type label works, and new projects record their tools in
  `settings.yml`
* `save_table()`, `save_figure()`, `save_model()`, `save_report()`, and
  `save_notebook()` split private and public output folders when sensitive
  data is on or the project lists `outputs_private_*` folders, whatever its
  type
* Framework's tools (`quarto`, `quarto_manuscript`, `quarto_slides`,
  `targets`, `renv`, `jupyter`, and `uv`) are defined in `inst/features/`,
  and its skill sets (`framework`, `ggplot2`) and package set
  (`tidyverse-analysis`) in `inst/sets/`, for framework.pub, framework-py,
  and fw to copy
* The project spec and layer schemas (`inst/schema/`) accept any lowercase
  id as `type`, which is now a label for the blueprint a project came from.
  Two optional fields are new: `tools`, a map of tool id to true or false
  (`quarto`, `renv`, `targets`, and so on), and `core_files`, false for
  bare structures that write no starter files or `.env`, and
  `settings_layout` (`split` or `flat`). `spec_check()`
  follows the schemas. A conformance fixture covers how `tools` merges
* New projects get two ggplot2 skills, `ggplot2-exploring` (quick,
  accurate figures for understanding data) and `ggplot2-publishing`
  (figures for papers, reports, and slides), listed in AGENTS.md. Each
  shipped skill now has a readable title in its frontmatter
  (`metadata: title:`), as in the Agent Skills format; `name` stays the id
  agents use. `ai_skills_update()` refreshes the ggplot2 skills too
* `publish(to = "github")` and `publish_notebook(to = "github")` publish to
  the project's GitHub Pages site. The rendered HTML and its `<name>_files/`
  folder are copied to `published/<slug>/` at the top of the repository
  (replacing what was there), only that folder is committed as
  "Publish <slug>", and the commit is pushed to the branch's upstream,
  origin, or another GitHub remote. Interactive sessions confirm first. The
  default slug is the file name in lowercase with other characters as `-`.
  The URL comes from Framework Cloud when the project has its token,
  otherwise from the GitHub remote. Framework Cloud's "Publish with GitHub Pages" turns on
  the site and adds the workflow that deploys `published/` from the default
  branch. Publishing from another branch warns. Pages sites are public, even
  from a private repository
* `docs_export(reference_path = )` also writes the reference for the
  r.framework.pub docs site, in the format shared with framework-py and fw
  (`inst/schema/docs-reference.v1.json`, described in
  `inst/schema/docs-site.md`). The guides now live in `docs/site/`, and each
  release attaches `docs-site.tar.gz`. Cloud functions and the user-wide
  configuration helpers have reference categories
* `git_security_audit()` and the data_security hook count a folder as
  private when its settings key contains `private`, its path has a
  `private`, `confidential`, or `sensitive` folder, or it is `cache`,
  `scratch`, or `logs`. Standard projects can commit files in `inputs/raw`
  and the other input folders, as their `.gitignore` allows; restricted
  data goes under a private folder. Before, every `inputs_*` and
  `outputs_*` folder counted as private, so the hook blocked any commit
  that included a data file in a standard project's inputs
* The pre-commit hook checks that framework (R) or framework-py (Python)
  is installed before running, and says so when neither is
* Fixed: `data_read()` and `data_info()` find catalog entries with dotted
  keys (`raw.survey:` under `inputs:`, or `inputs.raw.survey:` under
  `data:`), as `data_list()` shows them, and `data_add()` updates such an
  entry where it is
* Fixed: `data_save()` picks the folder from the longest leading part of the
  name that names a configured directory, so `inputs.private.raw.ids` goes
  to `inputs_private_raw`
* Fixed: `data_info()` marks a file private when any folder between the
  project root and the file is named `private`, not only its own folder
* Fixed: `data_add()` records `.por` files as `spss_por` and `.xpt` files as
  `sas_xpt`, and `data_read()` reads entries recorded the old way correctly
* Fixed: `scaffold()` reads `source_all_functions` from `scaffold:`, where
  new projects write it (then `options:`)
* Fixed: `settings_write(section = )` into a split file merges the values
  under the section key, with or without that wrapper in the values
* Fixed: `bootstrap()` no longer creates folders for directory entries that
  name a file, such as `presentation.qmd`
* Fixed: `settings_write(section = )` on a flat settings.yml (no `default:`
  section) added a `default:` block holding only that section, after which
  settings_read() ignored the file's other settings. It now writes the
  section at the top level
* SQL Server connections use the newest installed Microsoft ODBC driver
  (Driver 18 or 17) unless `odbc_driver` is set, instead of assuming 17
* Tests now run against real PostgreSQL, MySQL, MariaDB, SQL Server, and S3
  servers from `tests/integration/compose.yml` (shared with framework-py and
  fw) when they are running, and in CI on every push
* The `ai_sync` git hook is removed. Projects keep one `AGENTS.md`, which
  `CLAUDE.md` points to, plus skills, so there is nothing to sync.
  `git_hooks_enable("ai_sync")` is an error, an `ai_sync: true` left in
  settings.yml is ignored, and new settings no longer include it.
  `ai_sync_context()` is deprecated
* `bootstrap()` prepares a cloned project: it makes sure `.gitignore`
  ignores `.env`, creates `.env` from `.env.example` and lists empty
  variables (or asks for them when interactive), creates the project folders,
  creates or upgrades `framework.db`, restores packages (renv.lock or
  settings.yml), and installs the enabled git hooks. It never contacts the
  cloud. From a shell: `Rscript -e 'framework::bootstrap(interactive = FALSE)'`
* The pre-commit hook is now a short POSIX `sh` script shared with the
  Python package and `fw` (`inst/hooks/pre-commit`). It finds an R or Python
  runtime and runs the checks enabled in settings.yml, so enabling or
  disabling a hook no longer needs a reinstall. `git_hooks_install()` writes
  it where git looks (worktrees and `core.hooksPath` included), replaces
  hooks Framework wrote earlier without `force`, and keeps any other hook
  unless `force = TRUE`
* `setup("fw_...")` and the new `new(key = ...)` create cloud projects from
  the project's layers (pull v2), resolved with `spec_resolve()`, so cloud
  projects get the same `.framework/spec.json` record as local ones. A
  Python or Stata cloud project stops with a pointer to the right tool
* Registering a new project with Framework Cloud now sends its language (`r`)
* `git_security_audit()` now fails `private_data_exposure` for any tracked
  data file under a folder whose name contains private, confidential, or
  sensitive, even when that folder is not a configured directory (for
  example `inputs/private` added with `git add -f`). Configured folders now
  match on whole path segments, so `inputs/raw` no longer covers
  `inputs/raw_public`. The orphan scan skips `node_modules`
* Global settings refuse values for secret-looking variables in
  `defaults.env` (names containing PASSWORD, SECRET, TOKEN, ACCESS_KEY,
  API_KEY, PRIVATE_KEY, or CREDENTIAL), as specs already do
* Project specs: `spec_resolve()` merges spec layers over the package
  defaults, `spec_check()` reports problems, `project_create()` accepts a
  resolved spec, and `project_create_from_layers()` creates a project from a
  framework.pub layers file (headless mode for GitHub Actions). JSON Schemas
  for specs and layers ship in `inst/schema/`
* Sensitive projects (`security.sensitive`) get Claude Code deny rules and a
  fail-closed sandbox that keep the agent out of restricted directories
* Quarto notebooks, slides, and presentation projects get a full Quarto
  author block (`orcid`, `url`, and `affiliations` with department, city,
  and country) when author settings have those details. With only name,
  email, and affiliation, the one-line `author: "Name"` is unchanged. The
  spec and layers schemas accept the new author fields
* Opt-in framework.pub cloud integration (planned for 2.0): `cloud_login()`,
  `cloud_logout()`, `cloud_status()`, `cloud_settings()`, `cloud_sync()`,
  `ledger_push()`, `ledger_list()`, `data_verify()`, and `setup()` with a
  project token. Nothing contacts the cloud unless you connect explicitly
* Self-hosted Framework Cloud servers: `cloud_login(token, url = )` and
  `setup(token, url = )` take a server URL, tokens are stored per server,
  and the server you log in to becomes the default. Projects record their
  server as `FW_CLOUD_URL` in `.env`, so publishing and the ledger go back
  to the server the project came from. Plain `http` is accepted only for
  `localhost` and `127.0.0.1`. `cloud_status()` reports the server in use
  and where that setting came from
* `publish_notebook()` publishes to Framework Cloud when the project has no
  storage bucket and was set up from Framework Cloud, as `publish()` does.
  With neither, both functions name the two ways to fix it
* `publish()` and `publish_notebook()` take `slug` for Framework Cloud:
  `slug = "main-results"` names the document and turns on its readable URL,
  `slug = TRUE` does the same with the name derived from the file, and
  `slug = FALSE` turns it off. Each publish adds a new version, and the
  message shows the version number and the link to share
* Specs record a primary `language` (`r`, `python`, or `stata`; a layers
  file without one means `r`). The R package builds R projects only and
  names the right tool for the others: the Python package, or `fw` for Stata
  scaffolding
* Layer-merge conformance fixtures in `inst/conformance/` pin the merge
  rules shared by the R package, the Python package, and `fw`
* New `config_sync()` copies user settings, the saved Framework Cloud server,
  and token files from the folder the Python package and `fw` use
  (`~/.config/framework`) into R's config folder, when theirs are missing
  from R's or newer. R only reads that folder and never writes to it, and
  `fw_config_dir()` stays on `tools::R_user_dir()` (or `FW_CONFIG_HOME`)
* Fixed (security): projects created with `new()`, `new_project()`, and the
  other `new_*()` helpers got no `.gitignore`, so `.env` (which holds
  database passwords and the Framework Cloud project token) was committed
  in the initial commit. 1.1.0 is affected. Every project now gets the
  `.gitignore` for its type, and creation checks that `.env` is ignored
  before the first commit. `git_security_audit()` has a new
  `secrets_exposure` check that fails when git tracks a `.env` file.
  A later `!.env` line cannot re-include it: the last line that mentions
  `.env` decides, and creation asks git (`git check-ignore`) before the
  first commit and skips the commit if `.env` is still not ignored
* `spec_check()` rejects values for secret-looking environment variables
  (names containing PASSWORD, SECRET, TOKEN, ACCESS_KEY, API_KEY, PRIVATE_KEY, or
  CREDENTIAL). Specs pass through the cloud and into git, so those values
  belong in `.env`
* Fixed: `scaffold()` never set the random seed for new projects, which
  store `seed_on_scaffold` and `seed` under `scaffold:`. A project's own
  seed now also takes precedence over the user-wide `FW_SEED`, as
  documented, and `seed_on_scaffold: false` turns seeding off even when
  `FW_SEED` is set
* Fixed: `data_add()` recorded absolute paths in the data catalog, which
  broke once a project was moved or cloned. Paths inside the project are now
  stored relative to the project root
* `spec.v1.json` requires `render_dirs`, `packages`, `scaffold`, and
  `connections` only for R and Python specs, so Stata specs (scaffolded by
  `fw`) leave them out. In `layers.v1.json`, a layer's `kind` is optional,
  and `source.fw_version` records the `fw` version for Stata projects
* Spec schemas accept what Python projects need: `pypi` package sources and
  wider package names, `.py` data hooks, `jupyter` notebooks, and
  `source.origin: python`. `packages.use_renv`, `scaffold.set_theme_on_scaffold`,
  and `scaffold.ggplot_theme` are optional. R's `spec_check()` still accepts
  only what R can build
* `publish()`, `publish_notebook()`, `publish_dir()`, and `publish_data()`
  warn when the absolute path of any file they would upload contains
  "private" in any letter case, apart from the `/private/` that macOS puts
  in front of `/tmp`, `/var`, and `/etc`. The warning lists up to five
  paths. An interactive session asks before publishing, with No as the
  default. A non-interactive session stops unless `include_private = TRUE`.
  Publishing is always an explicit call, and nothing is uploaded
  automatically
* S3 uploads retry without the `public-read` ACL when the bucket has ACLs
  disabled (the AWS default for new buckets), leaving access to the bucket
  policy. They used to fail
* Fixed: projects created from a spec wrote `settings/connections.yml`
  without its `connections:` wrapper, so `db_connect()`, `db_list()`,
  `connections_list()`, and storage lookups found no connections. New
  projects get the wrapper, and `settings_read()` repairs projects already
  created that way
* Fixed: `save_table()`, `save_figure()`, `save_model()`, and the other
  `save_*()` helpers never recorded their outputs in `framework.db` when no
  comment was given, and `result_list()` without filters always returned an
  empty table. Both errors were swallowed. Results timestamps are now epoch
  seconds like the data, cache, and meta tables; older text timestamps
  still read
* Fixed: environment sections in `settings.yml` (for example `production:`)
  now replace sequences whole. A sequence of mappings used to be left
  unchanged, so such an override silently did nothing
* Fixed: `settings_write(section =)` finds split files relative to the
  settings file, so it works from a subfolder
* `data_list()` includes `name: path` shorthand catalog entries and returns
  its entries as a data frame (invisibly), as documented
* New `package_add()` records a package in the project's settings (CRAN,
  pinned, GitHub, or Bioconductor, optionally auto-attached) and installs
  it. The `framework-packages` skill and the generated AI context already
  told assistants to use it
* The `framework-outputs` and `framework-workflow` skills, the generated AI
  context, the cheatsheet, and the README now use current function names
  (`save_table()`, `save_figure()`, `save_model()`, `cache_remember()`,
  `db_query()`, `db_execute()`, and `storage_test()`) instead of removed
  ones. A test fails if a skill or the cheatsheet calls a function the
  package doesn't export

# framework 1.1.0

* `plumber` moved from Imports to Suggests. plumber pulls in `sodium`, which
  needs the system libsodium library and often fails to install on HPC
  clusters. The GUI (`gui()`, `setup()`) now asks you to install plumber when
  you launch it; nothing else needs it
* New standard `logs` directory for run logs and cluster job output. All
  project gitignore templates now ignore `**/logs/**` and `slurm-*.out`, and
  `security_audit()` treats `logs` as a private directory
* `scaffold()` git checks are now portable across platforms
* Skills-based AI context: new projects get a thin canonical `AGENTS.md` plus
  Framework skills installed in `.claude/skills/` (workflow, data, packages,
  outputs, and sensitive-data rules as separate SKILL.md files)
* `AGENTS.md` replaces `CLAUDE.md` as the default canonical AI context file;
  CLAUDE.md and .github/copilot-instructions.md are now thin pointer stubs
* New `ai_skills_update()` refreshes a project's Framework skills after
  upgrading the package
* `ai_regenerate_context()` falls back to `CLAUDE.md` for projects created
  before 1.1.0

# framework 1.0.0

* First stable release
* Zero CRAN check errors/warnings (1 acceptable note for global config object)
* Complete documentation for all exported functions
* Comprehensive test suite (300+ tests)

# framework 0.10.1

* Fixed non-ASCII characters in R source files for CRAN compatibility
* Fixed documentation for `subdir` parameter in `make_rmd()`, `make_revealjs()`, and `make_presentation()`
* Added missing package declarations to DESCRIPTION Suggests
* Improved `scratch_capture()` examples with `\dontrun{}`

# framework 0.10.0

* Initial preparation for CRAN submission
* Comprehensive data management system with declarative YAML catalogs
* SQLite, PostgreSQL, MySQL, DuckDB database connectivity
* Quarto-first notebook generation with stub templates
* S3-compatible object storage publishing
* Project scaffolding with reproducible environments
* Caching system with expiration support
* Git hooks integration for data security
* GUI for project management (via `gui()`)
