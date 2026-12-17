# hsaCEtool 0.0.0.9000

- Stand values from VRI (layer-table builds `stand_share`, `stand_share_cell`), built in the
  species pass: `treed`, the share of cells with VRI that are standing treed forest (every
  species, modelled or not; regenerating cells 0), the total the species shares are part of;
  and `broadleaf_regrown`, the mean broadleaf share of the stand in cuts that have regrown
  (class `regrown`), missing where there are none. Broadleaf = species crosswalk codes of
  `type` "Deciduous" (new optional column); codes with no type count as neither, and
  `species_summary_<year>.csv` gives their mean share in regrown stands
  (`regrown_untyped_mean`). Other projects: nothing changes unless they add these rows.

- `upload_models()` sends only the zips that changed: the fit zip when the fit changed, the
  coefficient zip when its tables or fill rules changed. A model whose fit is unchanged is no
  longer read or zipped again (a fit can be several GB), and its fit zip on Drive keeps its
  link. The upload record now keeps the fill rules' fingerprint (`fill_hash`), so a change to
  them alone is sent too; a record from before has it blank, so the next call sends each
  model's coefficient zip once, with its fill rules (no `force = TRUE` needed).

- Fill rules for maps: each fitted model gets a target `model_fill_<name>_file`, writing
  `<name>_fill.csv` (`model_fill_table()`): what the model tables fill where a covariate is
  missing, in the order they fill it. Time since disturbance gets its layer's `ts_nodata`
  where there was none (e.g. 200 for "no fire"), and `na_fill` covariates their value and
  their 0/1 `_na` column. The layer stacks for maps leave those cells missing, so code that
  maps a model (caribou_SSUD) can now fill them as the fit did (caribou_SSUD issue #31).
  `upload_models()` adds the file to the model's coefficient zip once it is built. Other
  projects: one new small target per model, nothing else reruns. A model already uploaded
  and unchanged is skipped as before, so its zip gets the file only with `force = TRUE`.

- Harvest classes (layer-table builds `harvest_class`, `harvest_class_cell`): the share of
  cells that were harvested and are still regenerating (class `regen`) or have regrown
  (`regrown`), going by each cell's last harvest, whatever came after it (a cut burned since
  still counts). Classes `regen_last` and `regrown_last` count only cells whose last event of
  any kind is the harvest, the rule the species layers use. Either way uncut patches VRI
  photographed later are left out and the regrowth years for harvest set the split. Builds
  `harvest_class_age`, `harvest_class_age_cell` (same classes) give the mean years since
  harvest of the class's cells over the same window or cell (missing where there are none).
  Built in the species pass, so they need species rows. Off by default: no change for other
  projects. Projects with species layers rebuild them once when they add these rows (same
  values).

- Models can fill missing covariates (`na_fill`, e.g. `{forest_age_90_end: 180}`): the value is
  used where the covariate is missing, and a 0/1 column `<name>_na` marks those rows for the
  formula (e.g. a "no stand age" term for rock and ice), so those steps stay in the model
  instead of being dropped or replaced. Off by default: no change for other projects. Code that
  predicts from such a model must fill the covariate and make the `_na` column the same way.

- Fix: downloads read archives over 2 GB (e.g. a 12.5 GB zip). reproducible opens those
  with a system program (`7z` or `unrar`, which must be installed), but with
  `reproducible.useCache = FALSE` (set for the pipeline) it could not find the program
  ("cannot coerce type 'closure'", reproducible issue #713). `prepInputs()` now runs with
  reproducible's caching on, in a temporary folder, while it downloads; nothing is kept
  between R sessions, and other projects need no change.

- Road builder (`landscape: disturbance: road_builder:`, `build_roads()`): roads from
  lines drawn on the road's centre, cut into short pieces, each dated by the most common
  year of the road strips (yearly snapshots drawn as polygons) within `match_m`; lines with
  no strip kept only where a condition shows they were built (with their own year); strips
  with no line thinned to centrelines (needs the `centerline` package). The category's
  layers use the built roads instead of the lines' and strips' features. Off by default:
  no change for other projects. `disturbance_cells()` gives the same cells as before.
- Fix: `prep_forest_age_map()` and `prep_fire_severity_map()` name the map's layer after
  the output file. It was named after a temporary file, so every rerun wrote a different
  file from the same map, and everything built from it (stand age, fire layers) was rebuilt.
  The next time a project remakes those maps, the layers built from them are rebuilt once
  more; after that, remaking a map no longer rebuilds them.

- Fix: `reading_settings()` is exported. Target commands call it when they run, so as an
  internal function the pipeline stopped with "could not find function". A new test fails
  whenever a target command calls an internal function.

- Inputs table: a restricted input may leave `url` and `path` blank, so its link stays out of
  tracked files; each computer gives it beside `input:` (e.g. a Drive link in local.yaml).
  The input is then still listed as used, and an error names any such input with no link.
- Disturbance sources read file by file: a source with `read_each_file: true`, or with a
  `yearly` file, gets one target per file (`disturb_file_<source>_<file>`, picking it from
  the download, and `disturb_read_<source>_<file>`, `read_disturbance_file()`) and one
  quick sorting step (`disturb_features_<source>`, `sort_disturbance_features()`: lookups,
  filter, shift, clip, rules and crosswalks). A reading target depends only on its own file
  and how it is read (`layer`, `sql_where`, `organize_polygons`, `crs`), so changing a rule
  or a crosswalk row, or adding a year, does not read the files again. Other sources are
  read as before (`prep_disturbance_features()` is unchanged; no project reruns).
- Yearly disturbance snapshots: a file with `yearly: {from, to, field}` is read once per
  year, `{year}` in its `file` or `layer` replaced by the year, keeping only the features
  whose `field` is that year (the first year: up to it) (`expand_yearly_files()`). Each
  feature then comes from the first snapshot that shows it, before later disturbance hides
  it (e.g. CHIP and CWS cumulative layers, where a road under a later cutblock drops out).
  Features and summary record the file name as written.
- Reading settings for those sources: `sql_where` (only matching features are read, by
  GDAL) and `organize_polygons` (`skip` or `only_ccw`; GDAL's OGR_ORGANIZE_POLYGONS). For
  layers dissolved into huge multipolygons (CWS), `skip` cut reading one area from about
  160 s to 7 s, with the same features and area. A source's `subfolder` names the folder,
  inside the download, that holds its files (e.g. a zip with one top folder).
- Fix: `check_config()` accepts a disturbance source with `path` (or `from`) instead of
  `url`, as the pipeline already did.

- Fewer reruns: targets that read big files now depend only on the settings of the source
  they read, not on a whole settings block. Changing a matching rule (`check_from`,
  `within_years`, `years_after`, `alone`, `unburned_dnbr`) no longer re-reads CanLaD,
  NTEMS or Pre-CanLaD (`events_*`, `fire_canlad_*`, `fire_ntems`) or redoes the fire
  outline cells (`fire_history_parts`); changing a `forest_age:` setting other than the
  age maps' own no longer remakes `forest_age_maps`. New targets `cfg_events_canlad`,
  `cfg_events_ntems`, `cfg_events_precanlad`, `cfg_fire_canlad`, `cfg_fire_ntems`,
  `cfg_fire_no_outline_within` and `cfg_forest_age_map`. Projects that update rerun these
  reading targets once (their commands changed); their results are the same, so nothing
  after them reruns.

- Stand-replacing fires for species and forest age: `landscape: events: stand_replacing:`
  puts in the event table (`disturb_events`) only the outline fires a satellite record
  sees (`stand_replacing_fires()`, targets `events_fire*`): before `check_from` (1950) every
  outline cell; then to `landsat_from - 1` (1984) where Pre-CanLaD records fire within a
  year, plus Pre-CanLaD fire with no outline (`alone`); from 1985 where CanLaD wildfire is
  in the outline's year or the next, or NTEMS fire within a year; plus the `no_outline`
  fires. A fire no record sees left the stand as it was. The fire covariates keep
  `fire_history`. Unset: the table uses `fire_history`, as before.
- Fix: `check_config()` no longer asks `forest_age: source: vri` for its own url and years;
  it checks the VRI releases and the `vri: fallback:` source instead.
- Fix: `landscape: fire: unburned_dnbr` failed with layer rows that leave their years blank
  (the cutoff year is now worked out in the `fire_groups` target).

- Fire history without unburned patches: `landscape: fire: unburned_dnbr` (e.g. 105)
  leaves out cells inside a fire outline that CanLaBS rates below that dNBR for that very
  fire, from CanLaBS's first year (1985). An earlier fire of the cell then shows through
  (each year from 1985 is put on the grid on its own). Fires before 1985, cells with no dNBR,
  and cells whose CanLaBS fire is a later one are kept. Unset: the fire history is unchanged.
  The CanLaBS maps are now made for this or for severity layers
  (`targets_fire_severity_maps()`), with their commands unchanged.
- Fires with no outline: `landscape: fire: no_outline:` adds cells where CanLaD wildfire
  (code 1) and NTEMS fire are within `within_years` (1) of each other and no NBAC/NFDB
  outline of those years covers the cell, dated by NTEMS's year
  (`ntems_fire_cells()`, `no_outline_fire_cells()`). Unset: unchanged.

- Forest age from VRI: `landscape: forest_age: source: vri` builds stand age each year
  from the VRI releases of `landscape: species: vri:` and each cell's last harvest or fire,
  with the release picked as for species (`build_forest_age_vri_year()`): years since the
  last event; VRI's age where VRI photographed the stand after the event and dates it more
  than `photo_age_margin` years before it (after the types in `photo_keep_types`); VRI's
  origin for undisturbed cells; and `forest_age: vri: fallback:` (e.g. `scanfi`) where VRI
  has no age or dates the stand after the year. The rules are applied by
  `forestInputs::standAgeFromEvents()` (forestInputs added to Suggests). Also writes a
  yearly table of how many cells took their age from each source. SCANFI and NTEMS stay
  the default, with their targets unchanged.
- New `landscape: regrowth: photo_keep_types`: the event types after which a stand VRI
  photographed after the event, and dated more than `photo_age_margin` years before it,
  counts as standing forest (species) and keeps VRI's age (forest age from VRI). Unset:
  fire and harvest, as before, so species layers do not change unless it is set.
- `cfg_regrowth`, `cfg_events` and `disturb_events` are now made whenever species or
  forest age from VRI need them (`targets_events()`); their commands are unchanged, so
  they do not rerun.

- BC cutblocks from a file: when `landscape: harvest: bc_cutblocks:` gives a
  `url` ending in .zip, .gdb or .gpkg (e.g. through a project inputs-table row
  for the record's whole-province "Complete Download", `Cut_Block_all_BC.zip`,
  about 560 MB, with `layer: Cut_Block_all_BC`), or a `path`, the file is
  downloaded once into `paths: input_cache` and read from there
  (`read_bc_cutblocks_file()`). No catalogue query, so a dropped connection
  cannot stop the run, and a change to the catalogue record's description
  (which reran the download and found the same cutblocks) no longer reruns it. A catalogue record stays the default,
  with its targets unchanged. Kept cutblock columns are now matched whatever
  their case (the file has `Data_Source`); the catalogue's are already upper
  case, so their output is unchanged.

- Human disturbance sources: four new optional settings for each file under
  `landscape: disturbance: sources: <name>: files:`. `layer` reads a named
  layer instead of the first (e.g. one yearly snapshot of several in a
  geodatabase). `filter` (a `where`/`match` condition, as in a rule) keeps only
  the features that meet it, e.g. a back-up source used only where the main
  one has no data. `shift` (`dx`, `dy` and a condition) moves the features that
  meet it, for a source known to be out of place in part of its area. `clip`
  (`area`, `keep: inside` or `outside`) keeps only the parts of features inside,
  or outside, a polygon file listed under the new `landscape: disturbance:
  areas:` (each read in place or downloaded, target `disturb_area_<name>`),
  e.g. a source used only where another has no data. None is set by default,
  so results for existing projects are unchanged (sources without `clip` keep
  the same commands).
  A source can also be a folder on this computer (`path`, absolute or relative
  to `paths: data_in`, or from the inputs table) instead of a `url`: its files
  are read where they are, without downloading (new `local_disturbance()`).

- Inputs tables can have a `citation` column: the key of each input's entry in
  the project's bibliography, for an input manifest or a report. Like
  `provider` and `terms`, it never reaches the pipeline.

- Pre-CanLaD v2 (1950-1984 Landsat disturbance, released with SCANFI v2 in
  2026) can replace the 1965-1984 CanLaD maps for harvest, through two rows in
  a project's own inputs table (see the config README, "Harvest"). New setting
  `landscape: harvest: canlad_old: unknown_year` (unset by default): v2 codes an
  unknown year as 999, which its read-me says to read as 1955; unset, those
  cells are left out (before, 999 would have been kept as a year). New argument
  `unknown_year` in `canlad_old_harvest()`. The first version has no 999
  values; the setting is not in the defaults and the `harvest_old` command only
  changes when it is set, so nothing reruns.

- Yearly fire severity layers from CanLaBS v2 (Canada Landsat Burned Severity,
  Natural Resources Canada), for each cell's most recent fire up to the year, or
  with `class` only fires in the past that many years. New builds:
  `severity_dnbr` (mean dNBR of the burned cells), `severity_high` and
  `severity_moderate` (share burned at high or moderate severity),
  `severity_unknown` (share burned from 1985 with unknown severity) and
  `severity_before` (share whose fire predates CanLaBS). New settings
  `landscape: fire_severity:` (the two CanLaBS rasters, by inputs-table name,
  url or path; `first_year` and `last_year`; the dNBR breaks `high: 568` and
  `moderate: 311`, from the CBI classes in Soverel et al. 2011) and inputs-table
  rows `canlabs_dnbr` and `canlabs_fire_year`. CanLaBS keeps one dNBR per cell,
  for its most recent fire, so an earlier fire of a cell that burned again later
  has unknown severity. New functions `prep_fire_severity_map()` and
  `build_fire_severity_year()`; targets `cfg_fire_severity`,
  `fire_severity_maps` and, per window, `fire_severity[_w<n>]_years` and
  `_files`. Projects without severity rows in their layer table get no new
  targets, so nothing reruns.

- `check_config()` now stops, when the settings are read, if a species,
  land-cover or forest-age layer is not a whole multiple of the finest layer of
  the same kind: these builders average their coarser layers from the finest
  one, so e.g. 90 m species cells cannot make 1200 m cells (13.3 across). Before,
  the build failed late, inside `terra::mask()` ("extents do not match"), after
  the finest layers were built. Settings that already worked are unaffected,
  so nothing reruns.

- Several BC VRI releases on the 30 m grid: new settings
  `landscape: species: vri: releases:` (a list of `{year, input}`, default
  none) and `asof_lag:` (default 1). Each release gets targets
  `vri_polygons_<year>` (`read_vri_release()`) and `vri_grid_<year>`
  (`vri_release_grid()`: a polygon-ID raster on the template with a margin and
  a table of polygon attributes with BC's species codes), so adding a release
  builds only it. `vri_releases()` checks the list. Archived releases go in
  the project's inputs table (BC keeps one folder per year from 2002 in the
  dataset folder). `read_vri_species()` now also keeps the photo year, age
  source and BEC zone and subzone by default; checks a web address before
  downloading (so an error page is never saved as the data) and, for BC's
  `current/` folder, falls back to the release's own year folder; finds the
  geodatabase inside a zip whose name differs; and stops naming any missing
  column. New argument `release`. With no releases listed (the default), no
  targets are added, so existing projects do not rerun.

- New `disturbance_events()`: every harvest and fire of each 30 m cell in one
  table (cell, year, type), from `harvest_history` and `fire_history`, with
  `last_event()` (each cell's latest event up to a year, and its type) and
  `next_event()` (its first event after a year). A fire and a harvest in the
  same year: the fire comes first. New setting
  `landscape: events: salvage_years:` (default `null`) marks a harvest soon
  after a fire as salvage logging, kept in the table but counted as part of
  the fire. For the coming VRI species and age builders; no target uses it
  yet, so existing projects do not rerun.

- New harvest source `landscape: harvest: source: bc_cutblocks`: BC's
  Harvested Areas of BC (Consolidated Cutblocks), read once from the BC Data
  Catalogue with `bcdata` (added to Suggests) and put onto the grid one year at
  a time (`download_bc_cutblocks()`, `prep_cutblock_polygons()`,
  `cutblock_years()`, `cutblock_cells()`, `bc_record_modified()`). It gives the
  same `harvest_history` as CanLaD, so the harvest layers and forest age resets
  use it unchanged. CanLaD stays the default; its targets are unchanged, and
  `cfg_harvest` leaves out the new settings, so existing projects do not rerun.

- New model setting `fit: cluster`, for models fitted on an HPC cluster
  (#16). The model's table is exported (as with `export: true`); target
  `model_fit_<name>_files` (`cluster_fit_files()`) waits for `<name>_fit.rds`
  and `<name>_fit_info.csv` copied back to `outputs/<project>/models/hpc/`,
  and `model_fit_<name>` (`read_cluster_fit()`) reads the fit only if the
  table MD5 in `_fit_info.csv` matches the current table. Its coefficient
  tables are then made, and `upload_models()` shares it, as for a model fitted
  in the pipeline. `fit:` is now `true`, `false` or `cluster`.
- `fit_model_file()` also writes `<name>_fit_info.csv`: the table file's MD5
  checksum, when the fit was made and how long it took, the threads, rows
  and animals, convergence and `pdHess`, and the R, hsaCEtool (and its
  GitHub commit), glmmTMB and TMB versions. A fit made on an HPC cluster can
  then be matched to the table it came from and to the versions that made it
  (first step of #16).
- New readers for tree species cover, each cutting a source to an area and
  writing files: `read_scanfi_species()` (SCANFI v2 crown closure by species,
  one 30 m raster per species and year, on the source's own grid) and
  `read_vri_species()` (BC VRI polygons overlapping the area, with their
  species, percents, crown closure and age). Their inputs are
  `scanfi_species` and `vri_r1` in the inputs table, named in the new
  settings section `landscape: species:`. Species layers built from them
  come later; nothing else changes.
- The hand-off of premade files between phases can run in the pipeline
  instead of by hand. In the phase that cleans the locations,
  `locations: premade_write: true` adds target `premade_files`
  (`write_premade_files()`), which writes the zips whenever the cleaned
  locations or study areas change, and `premade_upload: true` adds target
  `premade_upload` (`upload_premade_files()`), which uploads them to
  `premade_folder`. In the phase that reads them, `premade_check: true`
  checks each Google Drive link in `premade:` and the study area sources
  every run (`drive_file_version()`) and downloads a file again only when it
  changed, so `refresh: true` is no longer set by hand. All default to
  `false`; `write_premade()` and `upload_premade()` work as before.
- New setting `tracks: keep:` (`keep_track_fixes()`): keep only fixes whose
  columns hold the listed values for tracks and steps, e.g. `{GPS_VHF: [GPS,
  GPS-VHF]}` so a VHF relocation never forms a step. The dropped fixes still
  shape the study area. Target `track_fix_selection` counts the fixes and
  animals kept and dropped. The default `{}` keeps every fix, as before.
- Fire and harvest year (`build: fire_year`, `harvest_year`) are now averaged
  up the resolutions in steps: each 30 m cell's most recent year; at the
  finest resolution, the mean of its burned (harvested) 30 m cells; at each
  coarser one, the mean of the next finer resolution's cells (e.g. 1200 m =
  mean of its 240 m cells). Unburned cells are left out of the means. Before,
  every resolution took the most recent year of any of its 30 m cells. The
  layers are now saved as decimals (FLT4S). Rebuild these layers, the model
  tables and model land, and refit.
- Capped distances are named with `_adj`: in a formula, `dist_paved_240_adj_end`
  is `dist_paved_240_end` capped by `dist_paved_240_start` (as in
  `model: distance_cap:`), and the name stays `_adj` in the coefficient tables
  and in model land. A distance without `_adj` is never capped. Before, the
  distances matching `distance_cap: columns` were capped under their own
  names; `columns` is now refused: add `_adj` to the capped distances in the
  formulas. Model land now holds only the layers the formulas name.
- Each model's coefficient tables (and its upload zip) include
  `<name>_seasons.csv` (`model_season_table()`): the model's seasons, their
  dates, the days in each (`other` = days in no season) and whether the model
  used them.

- Local times labelled UTC: a source with `clock_time: true` has its times read
  as clock time in its `tz`, whatever zone they are labelled with (e.g. a
  trailing `Z`, which `fread()` reads as UTC). Before, `tz` had no effect on
  times already read as date-times. Not set (the default), times are read as before.
- New cleaning step `local_times` (list it first): for a file whose sources
  wrote times differently, reads the clock time of fixes with listed values of
  a column (e.g. `{column: DataSource, tz: {CMCRP: Etc/GMT+8}}`) in that time
  zone and converts them to UTC; other fixes are left as they are.
- `local_times` can find which collars' clocks followed daylight saving
  (`dst: {zone: America/Vancouver}`), per animal and period, from the shift of
  each collar's fix schedule at daylight saving changes (dates from the time
  zone database, so B.C.'s 2007 rule change is followed). Animals with no
  readable change borrow the answer of others with the same value; `overrides`
  replace any answer. Each period, its evidence and how it was decided are
  logged in `animal_decisions`. Without `dst`, nothing changes.
- Mortality records can be checked before they are applied. `mortality_records`
  settings `dead` (outcome values that mean a death; new column `outcome`),
  `tz` (dates are local days) and `qa` (each record compared with the fixes
  after its date: `ends_before`, `ends_on_date`, `moves_after`,
  `few_fixes_after`, `many_fixes_no_move`; flags in `skip`, by default
  `moves_after`, are not applied). Non-deaths with a date and animals with
  more than one record are listed. Every record's flag and action are in
  `animal_decisions`. A mortality source can name a `sheet` and a `herd`
  column: with `locations: herd: keep`, records for other herds are dropped
  and counted. `moves_after` uses movement among the fixes after the date
  (the step into the first is logged as `step_into_m`). Without the new
  settings, nothing changes.
- A mortality source can name a `sex` column (`columns: sex`): missing `sex`
  is filled from it for every animal with a record, whatever its outcome
  (logged in `animal_decisions`). Coded as for the capture log.
- New setting `locations: fill:` fills blank values of a column from another
  column's value after cleaning (target `locations`), e.g.
  `GPS_VHF: {by: DataSource, values: {Clay: GPS}}` for data sources whose
  file leaves the collar type blank. `by` defaults to `source`. Not set (the
  default), nothing changes.
- The `dop` step's `column` and the `duplicates` step's `dop_column` can list
  several columns (e.g. `[DOP, PDOP, HDOP]`): each fix's DOP is the first with
  a value. One column works as before.
- Target `fix_intervals` (`summarize_fix_intervals()`): hours between each
  animal's consecutive fixes after cleaning (mean, median, 10th and 90th
  percentiles, median of animals' medians), by animal and by each column in
  `locations: fix_intervals: by:` (default `[source, herd]`), to choose
  `tracks: rate_hours`.

- Optional herd selection: `locations: herd: keep:` lists the herds to use
  (final names, after `herd: rename:`); other herds' fixes are dropped right
  after the sources are combined, before cleaning (`keep_herds()`). Target
  `herd_selection` counts fixes and animals by herd and says which were kept.
  Empty (the default), every herd is kept, as before.
- `locations: study_area: add:` (optional) names polygons, such as herd ranges,
  joined to the buffered fixes in `make_study_area()` (new argument `add`), so
  the study area also covers places the fixes do not reach. A source (path or
  url), or `{target: <name>}` for a file made by a target of the project's own
  pipeline. The extended study area is built around both. Not set (the default), the study area is as before.

- `read_config()` has two optional arguments, for studies that run several
  pipelines from one set of settings: `shared`, settings files read between the
  package defaults and the project file (e.g. settings every pipeline shares),
  and `project_file`, a project settings file other than
  `<config_dir>/<project>.yaml` (e.g. a pipeline's `default.yaml`). A
  `default.yaml` in `config_dir` read either way no longer gives a warning.
  Without them, settings are read as before.
- Layer stacks for maps (`model_land:`; targets `model_land_spec`,
  `model_land_layers_file` and `model_land`, in `targets_maps()`): for each year
  in `model_land: years:`, one GeoTIFF,
  `outputs/<project>/model_land/model_land_<year>.tif`, with every covariate the
  models' formulas use, so a model can be mapped for that year from its stack
  alone (e.g. in caribou_SSUD). Replaces NMC_CEtool `scripts/7-SSUDmaps.R`.
  Layers are made as the model tables are: named as in the formulas without
  `_start` or `_end` (e.g. `prop_forest_240`); groups (`model: groups:`)
  combined by the same rules; each distance as it is and capped
  (`<name>_adj`, `model: distance_cap:`); layers that do not change in every
  stack, and years past a layer's last year using its last raster. Time since
  disturbance (`ts_*`) is left NA where there was none (the model tables use
  `ts_nodata`), for caribou_SSUD to fill in for its forecasts.
  `model_land_layers.csv` says what each layer is made from
  (`make_model_land_spec()`, `make_model_land()`, `write_model_land_spec()`).
- `upload_model_land()`, run by hand, zips each year in
  `model_land: upload_years:` with the layer list and puts it in the Drive
  folder `model_land: upload_folder:`, skipping years unchanged since their
  last upload.
- `upload_models()` and `upload_model_land()` no longer need `TAR_PROJECT` set
  before they are called: they set it to their project while checking that
  the results are up to date, then put it back.

- Input files can be named once in an inputs table (`inputs:
  inputs_<project>.csv`; `read_inputs_table()`) and referred to by name in the
  settings (`input: <name>`, or `<what>_input:` for `<what>_url`). Each row has
  the file's url or path and its title, theme (kind of data), access (`public`
  or `restricted`), provider, terms and notes, for an input manifest. The
  package's own table (`inst/extdata/inputs_default.csv`) has the national
  inputs, which `default.yaml` now names instead of giving their urls; a
  project's table adds to it and replaces its rows by name. `read_config()`
  puts the urls back where they were, so the settings, and the targets, are
  unchanged; the combined table is kept as `cfg$inputs_table`, with where each
  input is used (`used_in`).

- A disturbance source can take its categories from a crosswalk table
  (`crosswalk: crosswalk_<source>_<project>.csv`) listing every value of the
  fields used, instead of `category` or `rules` in the YAML
  (`read_disturbance_crosswalk()`, `apply_disturbance_crosswalk()`; see
  `config/README.md`, "Crosswalk tables"). `read_config()` turns each row
  into an exact-value rule, so the rest of the pipeline is unchanged.
- New target `disturb_uncovered` (`check_disturbance_coverage()`) lists the
  kinds of disturbance feature that no rule or crosswalk row covers in
  `outputs/<project>/disturbance_uncovered.csv`, and stops the run if there
  are any; the disturbance layers wait for it. Before, such features were
  left out with only a warning. The `disturb_history_*` commands change, so
  they rerun once; the layers after them rerun only if the features changed.
- In a rule's `where`, `""` now matches a missing value.
- The disturbance settings `unpaved_type` and `unpaved_type_field` are now
  `subtype` and `subtype_field`, a finer grouping within any category, not
  only unpaved roads. The `unpaved_type` column of the features, the
  disturbance summary and the combined files is now `subtype`. The merged
  Yukon files keep their `unpaved_type` column (name it with
  `subtype_field: unpaved_type`).

- `nanoparquet` is now a required package (Imports), not an optional one
  (Suggests). Every run with extraction reads and writes parquet files with it,
  and renv leaves optional packages out of a project's lock file, so a library
  restored from that lock lacked it.
- `download_movebank()`, `read_movebank()`, `read_yukon_reclass()` and the
  readers of xlsx tables now say which package to install when `move2` or
  `readxl` is missing.

- The helpers run by hand after a pipeline run (`write_premade()`,
  `upload_premade()`, `upload_models()`, `upload_combined_disturbance()`,
  `upload_yukon_disturbance()`, `run_pipeline()`, `push_store()`,
  `pull_store()`) find the settings and the targets store the same way in a
  repository with one targets project and its settings in `config/` (as
  before) and in one with several, each with its settings beside its
  `_targets.R` (e.g. YT_caribou's `pipelines/dataprep-caribou/config/NMC.yaml`).
  New argument `config_dir`; `project` may be the settings name or the
  targets project, and defaults to `TAR_PROJECT`. They no longer change
  `TAR_PROJECT` (except `run_pipeline()`, which runs that project).
  `push_store()` and `pull_store()` name the shared copy after the targets
  project.
- A disturbance source with no lookup tables no longer names a missing
  `disturb_lookup_` in its target's command (it worked only because the
  lookups were never read). The command changes, so those targets rerun.
- Downloads from a `url` work again with reproducible 3.2.1, which fails
  when `prepInputs()` is given the reading function itself. The reader (`fun`,
  or the default for the file type) is now passed as a call such as
  `sf::st_read(targetFile)`.
- New `upload_models()` puts fitted models marked `upload: true` (or named)
  in the Drive folder `model: upload_folder:`, as a zipped fit
  (`.rds`) and zipped coefficient tables (`.csv`), skipping models unchanged
  since their last upload. Run by hand after a pipeline run.
- `locations: sources:` can name a CSV table in `config/` (e.g.
  `locations_NMC.csv`), one row per source, read by the new
  `read_location_sources()`. It gives the same settings as sources typed in the
  YAML, including each source's study, herd and jurisdiction (`by_source`) and
  `study_column`/`herd_column`, plus `provider`, `terms` and `notes` columns
  the pipeline ignores (for the record of where each source came from).
- `locations: premade_folder:` can give file name patterns, each with its
  Drive folder (first match wins), e.g. the cleaned locations to a private
  folder and the study areas to a shared one; `upload_premade()` also takes
  them as `folders`. The matching (`upload_destinations()`) is not specific
  to premade files, so other uploads can use it.
- `locations: cleaning: params: exclude_points:` can name a CSV table in
  `config/` (`name`, `lon`, `lat`, `radius_m`, `notes`), read by the new
  `read_exclude_points()`; it gives the same settings as points typed in the YAML.
- Location source targets are named after each source's `name`
  (`locations_source_<name>`), not its position, so adding or reordering
  sources does not rerun the others. Names must be unique. This renames the
  targets of existing projects, so their sources are read (and downloaded)
  again once.
- A location source given by `url` is now downloaded and read in two targets
  (`locations_source_<name>_file` and `locations_source_<name>`), as a `path`
  already was. Download targets include only the settings that say which
  file a source is, so editing e.g. `columns` does not download it again.
- New setting `locations: freeze_downloads:` (default `false`): `true`
  downloads a location source, capture log or mortality file again only if its
  file is missing or has changed, or with `refresh: true`.
- Movebank sources no longer need `user:`; credentials come from the keyring.
- Seasons now come from a season table (CSV) with named sets of seasons
  (`model: season_table:` and `season_set:`; a model can use its own
  `season_set:`), read by the new `read_seasons()` and `season_dates()`.
  Season dates typed in `model: seasons:` are no longer read.
- Package created from the `caribou_CEtool_dataPrep` pipeline code, keeping the
  history of its `R/` and `tests/` folders.
- The default settings are now part of the package (`inst/config/default.yaml`);
  `read_config()` reads them from there, then the project's `config/` files. A
  project `config/default.yaml` is no longer read (with a warning).
- New `ce_session_setup()` sets the options and environment variables the
  pipeline needs; call it near the top of a project's `_targets.R`.
- Functions that target commands or projects call are exported; the rest are
  internal.
