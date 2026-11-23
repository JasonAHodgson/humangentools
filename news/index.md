# Changelog

## humangentools (development version)

- New
  [`plot_population_map()`](https://jasonahodgson.github.io/humangentools/reference/plot_population_map.md)
  maps populations from the bundled datasets, for scoping an analysis
  and choosing between datasets. Populations are selected by name (code,
  label or alternative label, or a
  [`get_pop_info()`](https://jasonahodgson.github.io/humangentools/reference/get_pop_info.md)
  table), by `region`, or by a longitude/latitude `bbox`; points are
  coloured by `source_dataset`, sized by `n_samples` and shaped by
  `temporal`. AADR populations have no `region` label, so use `bbox` to
  map them. Adds ‘ggplot2’ and ‘maps’ to Imports and ‘ggrepel’ (optional
  point labels) to Suggests.

- `population_label` now holds exactly one label per population. Where
  source datasets named the same group differently, the other names
  moved to a new `population_alt` column; `get_pop_info(population = )`
  matches either. The `population` column of
  [`get_sample_information()`](https://jasonahodgson.github.io/humangentools/reference/get_sample_information.md)
  is now looked up from `pop` rather than stored per sample, so a
  population can no longer split in two when samples are counted by
  `(pop, population)` – six populations did, including `GBR` (`British`
  and `British|English`) and `MXL`.

## humangentools 0.0.0.9000

- Initial functions for sample/population metadata lookup
  ([`get_sample_information()`](https://jasonahodgson.github.io/humangentools/reference/get_sample_information.md),
  [`get_pop_info()`](https://jasonahodgson.github.io/humangentools/reference/get_pop_info.md))
  and Axiom Human Origins SNP panel selection
  ([`get_panel_information()`](https://jasonahodgson.github.io/humangentools/reference/get_panel_information.md),
  [`get_axiom_snps()`](https://jasonahodgson.github.io/humangentools/reference/get_axiom_snps.md)).
- [`get_dplace_link()`](https://jasonahodgson.github.io/humangentools/reference/get_dplace_link.md)
  returns a candidate link table joining populations in the bundled
  genetic datasets (HGDP, 1000 Genomes, Pierron_2014) to societies in
  dplaceR’s D-PLACE data, so genetic and cross-cultural data can be
  combined via a common `soc_id`. Matching is a best-effort, fuzzy
  name/geography match rather than a guaranteed-correct crosswalk: every
  row carries a `confidence` tier (`"high"`/`"medium"`/`"low"`/
  `"none"`) and an unset `reviewed` flag, so `"medium"`/`"low"` rows
  should be checked before being relied on. See
  `data-raw/build_dplace_link.R` to regenerate the table.
