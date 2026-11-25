# StanFlowR (development version)

## New features

* `copy_model_from()`: create a child Stan model from an existing parent
  model, the Stan/Torsten analogue of `bbr::copy_model_from()`. Copies the
  parent's `.stan` file into the standard `Models/<child>/model/<child>.stan`
  layout with a new header (`Parent:`, date, description) above the
  parent's original content (marked "Inherited from `<parent>`"), writes
  a `Models/<child>/model/<child>.meta.yml` metadata file (parent,
  `based_on`, description, tags, created date, user, parent `.stan`
  MD5), and optionally copies/renames the parent's data (`copy_data`,
  default `TRUE`) and init files plus `make_init.R` (`copy_inits`,
  default `FALSE`). Never copies fit output (CSV/`.rds`).
* `model_lineage()`: trace a model's `parent` chain back to its root.
* `model_tree()`: table of all models under `Models/` with their parent,
  description, and tags.
* `check_parent_changed()`: compare a parent's current `.stan` MD5
  against the one recorded when a child was copied from it.

## Internal

* Added `yaml` to `Imports` (used by the metadata read/write helpers
  above only).
