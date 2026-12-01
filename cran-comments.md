# CRAN submission comments

This is an update to version 0.3.0, addressing reviewer comments from
Ecological Informatics. Version 0.2.3 is currently on CRAN.

## Changes since 0.2.3

* `preferred_guilds` argument in `assign_guild_ants()` and `antclassify()`
  enables programmatic guild assignment for genera with multiple
  alternatives, supporting fully reproducible pipelines with `ask = FALSE`.
* New column `antclassify_guild_is_ambiguous` flags genus-level assignments
  with more than one possible guild.
* `guild_alternatives` extended to include *Solenopsis* and *Gnamptogenys*.
* All internal databases now carry a version identifier (`attr(x, "version")`).
* `validate_species_names()` records `gbif_access_date` and `rgbif_version`
  for reproducibility; `rgbif` moved to Suggests.
* *Neocerapachys* classified as `DataDeficient`.
* Non-ASCII characters removed from internal databases.
* NEWS.md documents all changes.

## R CMD check results

0 errors | 0 warnings | 1 note

## Note

`checking for future file timestamps ... unable to verify current time`

This note is a local environment limitation (this Windows machine has no
synchronized clock). It does not originate from package code and does not
appear on CRAN's check machines.

## Downstream dependencies

There are no downstream dependencies for this package.
