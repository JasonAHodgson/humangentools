# Map the locations of populations in the bundled genetic datasets

`plot_population_map` draws a map of populations from the package's
bundled genotype datasets, for scoping a population genetics analysis:
which groups have been sampled in a region, by which projects, and with
how many individuals. Points are coloured by `source_dataset` and sized
by `n_samples`, so where two projects sampled the same group (HGDP and
SGDP resequenced the same cell lines, for instance) the choice between
them is visible on the map.

## Usage

``` r
plot_population_map(
  populations = NULL,
  region = NULL,
  bbox = NULL,
  dataset = NULL,
  temporal = NULL,
  location = c("origin", "sampling"),
  labels = FALSE,
  facet = FALSE,
  jitter = 0,
  pad = 5
)
```

## Arguments

- populations:

  A character vector of population codes or names, or a data frame with
  a `pop` column (for example from
  [`get_pop_info()`](https://jasonahodgson.github.io/humangentools/reference/get_pop_info.md)).
  Default `NULL` (no filtering by name).

- region:

  A character vector of regions, matched against the `region` column of
  [`get_pop_info()`](https://jasonahodgson.github.io/humangentools/reference/get_pop_info.md).
  Default `NULL`.

- bbox:

  A numeric vector `c(lon_min, lon_max, lat_min, lat_max)`. Keeps
  populations whose mapped coordinates fall inside the box, and sets the
  map extent to the box. Default `NULL`.

- dataset:

  A character vector of source datasets to include (see
  [`get_dataset_info()`](https://jasonahodgson.github.io/humangentools/reference/get_dataset_info.md)).
  Default `NULL` (all datasets).

- temporal:

  One or both of `"modern"` and `"ancient"`. Default `NULL` (both).

- location:

  One of `"origin"` (the default) or `"sampling"`; which coordinate pair
  to map.

- labels:

  Logical; label each point with its `population_label`. Uses 'ggrepel'
  if it is installed, otherwise plain text. Default `FALSE`.

- facet:

  Logical; draw one panel per source dataset. Default `FALSE`.

- jitter:

  Amount of random displacement, in degrees, applied to points so that
  populations at identical coordinates do not hide each other. Default
  `0` (no jitter).

- pad:

  Degrees of margin added around the plotted points when setting the map
  extent. Ignored when `bbox` is given. Default `5`.

## Value

A ggplot object. The plotted populations, one row each, are in its
`$data` element, with the columns returned by
[`get_pop_info()`](https://jasonahodgson.github.io/humangentools/reference/get_pop_info.md).

## Details

Populations can be chosen in three ways, which can be combined:

- by name, through `populations`: a character vector matched against the
  canonical `pop` code, `population_label` and `population_alt` (so
  `"YRI"`, `"Yoruba"` and `"YorubaHGDP"` all work), or a data frame such
  as the output of
  [`get_pop_info()`](https://jasonahodgson.github.io/humangentools/reference/get_pop_info.md);

- by `region`, matched against the `region` column of
  [`get_pop_info()`](https://jasonahodgson.github.io/humangentools/reference/get_pop_info.md);

- by `bbox`, a longitude/latitude bounding box.

If none is given, every population (after the `dataset` and `temporal`
filters) is plotted. When more than one is given, a population must
satisfy all of them.

**Regions and the AADR.** The `region` labels come from the HGDP, 1000
Genomes and other modern panels. AADR populations do not carry a
`region` label, so a `region` query silently misses them. To find AADR
populations in an area, use `bbox` instead of (not as well as) `region`;
the function says so in a message when a `region` query could have
missed them.

**Coordinates.** Each population has an origin and a sampling location
(see
[`get_pop_info()`](https://jasonahodgson.github.io/humangentools/reference/get_pop_info.md));
`location` chooses which is mapped. Some populations have no origin
point (for example diaspora cohorts such as 1000 Genomes ACB). These are
dropped with a warning naming them, rather than placed at their sampling
site, which would put them in the wrong place. Use
`location = "sampling"` to map where the samples were collected.

Several datasets often give the same group identical coordinates.
`jitter` (in degrees) spreads overlapping points apart; `facet = TRUE`
draws one panel per dataset instead.

## Examples

``` r
# \donttest{
# named populations; names can be codes, labels or alternative labels
plot_population_map(c("Yoruba", "Mandenka", "Biaka", "LWK"))


# all present-day populations in a region, compared across datasets
plot_population_map(region = "Africa", temporal = "modern", facet = TRUE)
#> AADR populations have no `region` label and are not matched by `region`; use `bbox` to include them.
#> Warning: 13 population(s) have no origin coordinates and are not plotted: ACB, ACBIGSR, ASW, ASWHapMap, BantuUNK, BatwaPER, BurungeUNK, IgboUNK, KigaPER, KongoUNK, .... Try location = "sampling" to map where they were sampled.


# ancient and modern AADR populations in a box around Britain
plot_population_map(bbox = c(-11, 2, 49, 61), dataset = "AADR")
#> Warning: 88 population(s) have no origin coordinates and are not plotted: ASWAADR, ASW-oEuropeAADR, ASW-oNativeAmericanAADR, Altaian-oAADR, AncestorAADR, AvarAADR, AymaraAADR, BENAADR, BIRAADR, BIR-oAADR, .... Try location = "sampling" to map where they were sampled.


# the plotted table, for choosing datasets
p <- plot_population_map(region = "Oceania")
#> AADR populations have no `region` label and are not matched by `region`; use `bbox` to include them.
p$data[, c("pop", "population_label", "source_dataset", "n_samples")]
#>                   pop population_label source_dataset n_samples
#> 1      AustralianSGDP       Australian           SGDP         2
#> 2    BougainvilleHGDP       Melanesian           HGDP        11
#> 3    BougainvilleSGDP     Bougainville           SGDP         2
#> 4           DusunSGDP            Dusun           SGDP        24
#> 5        HawaiianSGDP         Hawaiian           SGDP         1
#> 6          IgorotSGDP           Igorot           SGDP        35
#> 7           MaoriSGDP            Maori           SGDP         1
#> 8 PapuanHighlandsHGDP           Papuan           HGDP         6
#> 9     PapuanSepikHGDP           Papuan           HGDP         8
# }
```
