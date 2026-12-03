# AntClassify 0.3.3

* Test coverage raised from 58.5% to 75.3% (`covr`). New tests cover
  `antclassify_community()` (0% to 95.7%) and `validate_species_names()`
  (0% to 64.8%), the latter with the HTTP call mocked so that the suite runs
  offline.
* Figure titles standardised to sentence case across the four plotting
  functions (e.g. "Functional guilds: AntClassify"); rotated species labels
  enlarged from 9 to 11 pt for legibility at print size.
* Added `inst/CITATION`.
* Removed a stray `generic_db.csv.bak` from `inst/extdata`.

# AntClassify 0.3.2

* `exotic_db` (now version 3.0.0) carries per-species evidence instead of
  empty placeholders. Every one of the 25 species was cross-checked against
  the GABI database (release of 18 January 2020, the data underlying
  antmaps.org), Wong et al. (2023) and Bertelsmeier et al. (2017). The
  unverified columns `in_gabi` and `in_antmaps` were replaced by
  `gabi_records`, `gabi_native_brazil`, `wong2023_records`, `wong2023_brazil`
  and `cross_check_note`; `in_bertelsmeier_2017` is now populated. One
  disagreement between sources is recorded for *Strumigenys lanuginosa*:
  GABI places its two Brazilian records (Parana and Rio de Janeiro) within
  the native range, whereas Wong et al. (2023) codes both as established
  outdoors. The package follows Wong et al. (2023) and keeps the species in
  the list.

* `check_endemic_atlantic_ants()` no longer keeps its own hard-coded species
  list: it reads the exported `endemic_db` directly. The two copies had
  diverged (_Camponotus_ "xantogaster" vs. "xanthogaster"), so that species was
  never detected. A regression test now fails if the screened list and the
  exported dataset ever differ.

* New dataset `atlantic_ants`: a real 20-site x 105-species pitfall matrix from
  the Parque Estadual do Rio Doce (Minas Gerais, Brazil), extracted from the
  ATLANTIC ANTS dataset (Silva et al. 2022, doi:10.1002/ecy.3580). It is used
  to illustrate `antclassify_community()` on field data across a land-use
  gradient. The simulated `ant_community` is retained for examples that must
  exercise every classification branch.

* `validate` now defaults to `FALSE` in `antclassify()`,
  `assign_guild_ants()`, `check_exotic_ants()`,
  `check_endemic_atlantic_ants()` and `check_rarity_atlantic_ants()`.
  Out-of-the-box results therefore no longer depend on network availability
  or on the GBIF backbone version at run time. Set `validate = TRUE` to opt
  in; the backbone UUID, DOI and access date are stored as attributes on the
  output.
* `ask` now defaults to `interactive()` rather than `TRUE`, so the pipeline
  never blocks waiting for console input in non-interactive sessions
  (`Rscript`, `R CMD check`, `knitr`, CI).
* Fixed the vignette, which accessed the non-existent list elements
  `$exotics` and `$endemics`; the pipeline returns `$exotic` and `$endemic`.

# AntClassify 0.3.1

* `validate_species_names()` now records the GBIF backbone UUID and DOI
  as attributes (`gbif_backbone_uuid`, `gbif_backbone_doi`) in addition
  to `gbif_access_date` and `rgbif_version`, fully addressing reviewer
  comment 7c on reproducibility.
* Added `covr`-based coverage report (see `coverage/index.html`).

# AntClassify 0.3.0

## Breaking changes

- `validate_species_names()` now returns a community matrix with two
  additional attributes: `gbif_changes` (data frame documenting every
  name checked) and `gbif_access_date`. Use `return_changes = TRUE` to
  get a list with both the matrix and the changes table.
- Results from `validate_species_names()` are now cached locally
  (controlled by `use_cache = TRUE`, default) to ensure reproducibility.

## New features

- `assign_guild_ants()` now accepts a `preferred_guilds` argument (named
  list) for programmatic specification of guild assignments in genera with
  multiple options. Works with `ask = FALSE` for fully reproducible workflows.
- New column `antclassify_guild_is_ambiguous` in the output of
  `assign_guild_ants()`, flagging genera with more than one available guild
  option (currently: *Camponotus*, *Heteroponera*, *Neoponera*, *Pheidole*,
  *Solenopsis*, *Gnamptogenys*).
- Extended `guild_alternatives` to include *Solenopsis* and *Gnamptogenys*,
  covering all hyperdiverse genera highlighted by the reviewer.

- `assign_guild_ants()` gains an `ask` argument (default `TRUE`) to
  control interactive resolution of ambiguous guilds. Set `ask = FALSE`
  for reproducible non-interactive scripts.
- `antclassify()` and `antclassify_community()` gain an `ask` argument,
  passed through to `assign_guild_ants()`.
- New column `antclassify_assignment_level` in the output of
  `assign_guild_ants()`, indicating whether the assignment was made at
  the genus or species level.
- New column `antclassify_guild_notes` and `antclassify_foraging_strategy`
  in the output of `assign_guild_ants()`.
- `check_exotic_ants()` now distinguishes between `Exotic` and
  `Exotic (native in some regions)` species and returns a `source`
  column documenting the origin of each record.
- `check_rarity_atlantic_ants()` now distinguishes `Unassessed`
  (absent from `rarity_db`) from assessed rare species. The function
  also explicitly warns that its output applies only to the Atlantic
  Forest biome.

## Database updates

- `generic_db` v1.0.0: 48 genera (was 45).
  - Corrected guild for *Solenopsis* (now generalist omnivores),
    *Strumigenys* (now cryptic litter predators), *Wasmannia*
    (now generalist omnivores), *Pseudomyrmex* (now generalist omnivores).
  - Standardized Guild 2 string to `Generalist predators (dominant, cryptic, epigeal, or arboreal)`.
  - Added `guild_notes` and `foraging_strategy` columns.
  - Added `guild_status` values `DataDeficient` (for *Neocerapachys*) and
    `AssignedWithNotes` (for *Rasopone*, *Megalomyrmex*, *Basiceros*).
- `exotic_db` v2.0.0: 25 species (was 19).
  - Integrated records from Wong et al. (2023) and Vieira (2025).
  - Added `source` and `native_in_some_brazil_regions` columns.
- `rarity_db` v2.0.0: 120 species.
  - Standardized `rarity_form` labels to `Form 1`, `Form 2`, ..., `Form 7`
    (previously `Form1` ... `Form7`).
  - Added `assessed` column (TRUE for all 120 species).
  - Removed the old `status` column (all entries were `Rare`).
- All databases now carry a `version` attribute, printed to the console
  when the corresponding classification function runs.

## Internal improvements

- Moved source datasets to `inst/extdata/` for full reproducibility.
- Updated tests to reflect new guild strings and status values.

# AntClassify 0.2.3

- Initial CRAN submission.
