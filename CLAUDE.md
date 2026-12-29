# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

**PeloDatero Stats** (formerly LMB Analytics): a Shiny app (R) for exploring Liga Mexicana de Béisbol stats from 2005 on, and Liga Mexicana del Pacífico (LMP) regular-season stats from 2010-11 on: players (stats, leaders, profile), teams, comparisons, standings, game logs, pace, attendance, guts/park factors, PDF reports, and an LLM assistant. The UI text is in **Spanish**, so new labels should be Spanish too; code and comments are in English. It is deployed to Posit Cloud from the GitHub repo (via `manifest.json`) and to shinyapps.io (account `axelmora`, see `rsconnect/`), which is being discontinued.

Although it has a `DESCRIPTION` file, this is **not** an R package. `app.R` is the entry point and `source()`s everything. renv reads `DESCRIPTION` to decide which packages to keep, so keep its `Imports` in step with what the code uses.

`README.md` covers running, replacing the data snapshot and deploying. `PROGRESO.md` logs every migration phase and step with its commits and files; add an entry when finishing a step of that work.

## Commands

```r
renv::restore()                          # .Rprofile activates renv
renv::snapshot()                         # after adding/removing a package
shiny::runApp()                          # from the repo root: data paths are relative
testthat::test_dir("tests/testthat")     # all tests
testthat::test_dir("tests/testthat", filter = "modules")   # one file (test-modules.R)
rsconnect::writeManifest(); rsconnect::deployApp(appName = "lmb_stats")
```

```sh
Rscript scripts/benchmark.R              # startup, memory and query times (docs/benchmark.md)
Rscript scripts/parity_v3_vs_gold.R      # v3 .rds vs Gold comparison (docs/parity_report.md)
```

`data/lmb_gold.duckdb` (~70 MB) and `data/lmp_gold.duckdb` (~30 MB) are committed to git because Posit Cloud deploys from the repo; GitHub rejects files over 100 MB. `OPENAI_API_KEY` in `.Renviron` is needed only for the Asistente tab. There is no lint configuration.

## Architecture

**Data.** `R/data_access.R` is the only code that reads data. It opens one Gold snapshot per league, `data/lmb_gold.duckdb` and `data/lmp_gold.duckdb` (override with `LMB_GOLD_PATH` / `LMP_GOLD_PATH`), **read-only**, one connection per league and process, and exposes `get_*()` functions. Modules call those functions and never contain SQL or read files. Rules in that file:
- **League.** Every `get_*()` reads the snapshot of `current_league()`: the `with_league()` override, else the Shiny session's league (`session$userData$league`, set in `app.R` from `?liga=`), else LMB. Per-league traits live in `LEAGUES` (`divisions`, `legacy`, `winter`, `logo`); UI and servers branch on `league_info()`, never on the league code. The UI is a function of the request (`ui(req)`), built inside `with_league()`. The selector in the navbar is a plain link, so switching league starts a new session. Never mix the two leagues in one table or leaderboard (their weights differ). `R/_disable_autoload.R` must stay: Shiny's autoload of `R/` sourced `data_access.R` twice, into two environments with separate league state.
- LMP seasons span two years: keys stay `"2025"`, display goes through `season_label()` / `season_choices()` (`"2025-26"`); `lmb_table()` and the CSV export relabel `Year`/`Season` themselves. LMP has no divisions (`division_id` NULL: `get_h2h_matrix()` / `get_standings_evolution()` take `division_id = NULL` for the whole league) and no v3 legacy files (empty tables). Both leagues have measured park factors and a venue catalogue (`gold.dim_venue`, the source of venue names and cities).
- SQL is built from fixed fragments; user values travel only as `?` params. Column/stat names come from whitelists (`LEADER_STATS`, `MIN_COLUMN`, …).
- Gold seasons are VARCHAR (`"2018.1"`, `"2018.2"`, no 2020). `player_*.Team` is an abbreviation and `team_*.Team` a full name; both resolve to `team_id` through `gold.dim_team`. Filter values for teams are `team_id`; `"All"` means no filter.
- Innings travel as outs (`Outs`, `O`); `format_ip()` renders baseball notation. Rates are recomputed from components when aggregating.
- Gold has one row per player-team-season (decision D1). Some rows have a team id as `PlayerId`; leaders exclude them.
- `validate_gold()` runs at startup; if tables/columns are missing, `app.R` serves an error page instead of the app.
- `snapshot_key()` is part of every `bindCache()` key, and it starts with the league code, so the cache never mixes snapshots.

A few non-Gold files are still read: `data/cache/{rosters,trans,team_colors_nte,team_colors_sur}.rds` and `data/static/venue_capacity.csv` (see `lmb_legacy_files`), `data/static/team_logos.csv` (team logos of both leagues, images in `www/img/logos_{lmb,lmp}/`; league logos are `LEAGUES$<lg>$logo`), plus `data/static/glosario_stats.md`, the stats glossary written by `lmb_etl_v4` (optional; `get_stats_glossary()`). Replace it with the ETL's copy when the ETL changes it; it lives in `data/static/` because `docs/` is not deployed. The other files in `data/cache/` are unused (`docs/unused_data_files.md`) and must not be deleted. Don't mix v3 and Gold data, and don't change the ETL; report gaps in Gold instead. Decisions D1–D12 are in `docs/migration_plan.md`.

**Modules** live in `R/modules/` and are registered by hand: `source()` the file in `app.R`, then wire UI and server. (`tests/testthat/setup.R` sources every module file automatically, but a new helper in `R/helpers/` has to be added there by hand.) Naming is mixed: `ui_<name>`/`server_<name>` for most, `<name>UI`/`<name>Server` for filters, comparison and chatbot.

**Shared filters.** `new_filter_state()` (in `mod_player_filters.R`) creates one `reactiveValues` per session (season, team, position, min_level). `playerFiltersServer(id, state)` and `teamFiltersServer(id, state)` sync their inputs with it and return reactives (`season()`, `team()`, `position()`, `min_level()`), which `app.R` passes to the page servers. `min_level` is `"qual"`, `"all"`, `"low"`, `"mid"` or `"high"` (`MIN_LEVELS` in data_access).

**Layout.** `bslib::page_navbar` (Bootstrap 5) with `navset_pill` sub-sections. Every `nav_panel` has an explicit `value`; the shareable URL (`R/helpers/url_state.R`) writes and restores `tab`, `sub` (sub-nav ids in `URL_SUBNAV`), filters and the profile player, so keep those values stable. Home tiles call `nav_select("tabs", <value>)`.

**UI helpers** (`R/helpers/`, `theme.R` sourced first):
- `theme.R`: `lmb_pal` (single palette source; `lmb_css_vars()` exports it as CSS variables), `lmb_theme()`, `lmb_card()`, `lmb_page_header()`, `lmb_toolbar()`, `lmb_field()`, `lmb_kpi()`.
- `tables.R`: `lmb_table()` renders **every** table (Spanish labels from `col_labels`, decimals from `stat_digits` in `format.R`, percentile colours for `key_metrics`, sticky columns, accent-insensitive search, glossary tooltips on headers).
- `views.R`: column views (`COLUMN_VIEWS`, `apply_view()`), CSV export (`write_view_csv()`).
- `inputs.R`: `player_search_input()` / `update_player_search()`, a server-side, accent-insensitive selectize.
- `glossary.R`: header definitions. `plotting.R`: `theme_lmb()` for ggplot.
- Styles live in `www/lmb.css` and use only `--lmb-*` variables.

**Chatbot** (`R/modules/mod_chatbot.R`) is built on `ellmer` (one `chat_openai()` client per session, so it keeps the conversation; its tools are pinned to the session's league with `with_league()`, since they may run outside the reactive context while streaming) and `shinychat` (`chat_ui()`, streaming through an `ExtendedTask`; it does not use `chat_server()`, which enables attachments and shows errors in English). Figures come only from tools (`chat_tools()`): `lideres`, `buscar_jugador`, `carrera_jugador`, `temporadas_jugador`, `equipos`, `asistencia`, `definicion` (ETL glossary formulas) and `standings` work on `get_*()` results; `consultar_datos` runs model-written dplyr code in a sandbox whose parent is `emptyenv()`, over `get_chatbot_datasets()`. The app glossary, the team catalog, the Gold conventions and the ETL glossary's general rules (qualification, quirks) go straight into the system prompt (`chat_system_prompt()`). Env vars: `OPENAI_API_KEY`, `LMB_CHAT_MODEL`, `LMB_CHAT_MAX_QUESTIONS`. Tests never call OpenAI; `Rscript scripts/eval_chatbot.R` asks 20 real questions (a few cents) and checks the figures. Improvement plan and progress: `docs/chatbot_mejoras.md`.

**Tests** (`tests/testthat/`): `setup.R` sources the app files; module servers are tested with `shiny::testServer`. `testServer` doesn't catch reactive reads outside a reactive context at module start-up, so also boot the app and open the tab after changing a module.

**Deploy.** Posit Cloud builds from the repo using `manifest.json`: regenerate it with `rsconnect::writeManifest(appPrimaryDoc = "app.R")` and commit it after changing packages or the snapshot (it stores the snapshot's checksum). For shinyapps.io, `.rscignore` keeps `docs/`, `scripts/`, `tests/`, `.secrets`, `.RData` and other non-runtime files out of the bundle; check with `rsconnect::listDeploymentFiles(".")`.

**ETL.** `daily_etl.R` is the old v3 pipeline (baseballr → Google Sheets → `.rds` in the working directory); the app no longer depends on it. Gold comes from `lmb_etl_v4`, which is not in this repo.
