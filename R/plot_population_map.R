#' Map the locations of populations in the bundled genetic datasets
#'
#' `plot_population_map` draws a map of populations from the package's bundled
#' genotype datasets, for scoping a population genetics analysis: which groups
#' have been sampled in a region, by which projects, and with how many
#' individuals. Points are coloured by `source_dataset` and sized by
#' `n_samples`, so where two projects sampled the same group (HGDP and SGDP
#' resequenced the same cell lines, for instance) the choice between them is
#' visible on the map.
#'
#' Populations can be chosen in three ways, which can be combined:
#'
#' * by name, through `populations`: a character vector matched against the
#'   canonical `pop` code, `population_label` and `population_alt` (so `"YRI"`,
#'   `"Yoruba"` and `"YorubaHGDP"` all work), or a data frame such as the output
#'   of [get_pop_info()];
#' * by `region`, matched against the `region` column of [get_pop_info()];
#' * by `bbox`, a longitude/latitude bounding box.
#'
#' If none is given, every population (after the `dataset` and `temporal`
#' filters) is plotted. When more than one is given, a population must satisfy
#' all of them.
#'
#' **Regions and the AADR.** The `region` labels come from the HGDP, 1000
#' Genomes and other modern panels. AADR populations do not carry a `region`
#' label, so a `region` query silently misses them. To find AADR populations in
#' an area, use `bbox` instead of (not as well as) `region`; the function
#' says so in a message when a `region` query could have missed them.
#'
#' **Coordinates.** Each population has an origin and a sampling location (see
#' [get_pop_info()]); `location` chooses which is mapped. Some populations have
#' no origin point (for example diaspora cohorts such as 1000 Genomes ACB).
#' These are dropped with a warning naming them, rather than placed at their
#' sampling site, which would put them in the wrong place. Use
#' `location = "sampling"` to map where the samples were collected.
#'
#' Several datasets often give the same group identical coordinates. `jitter`
#' (in degrees) spreads overlapping points apart; `facet = TRUE` draws one panel
#' per dataset instead.
#'
#' @param populations A character vector of population codes or names, or a
#'   data frame with a `pop` column (for example from [get_pop_info()]).
#'   Default `NULL` (no filtering by name).
#' @param region A character vector of regions, matched against the `region`
#'   column of [get_pop_info()]. Default `NULL`.
#' @param bbox A numeric vector `c(lon_min, lon_max, lat_min, lat_max)`. Keeps
#'   populations whose mapped coordinates fall inside the box, and sets the map
#'   extent to the box. Default `NULL`.
#' @param dataset A character vector of source datasets to include (see
#'   [get_dataset_info()]). Default `NULL` (all datasets).
#' @param temporal One or both of `"modern"` and `"ancient"`. Default `NULL`
#'   (both).
#' @param location One of `"origin"` (the default) or `"sampling"`; which
#'   coordinate pair to map.
#' @param labels Logical; label each point with its `population_label`. Uses
#'   'ggrepel' if it is installed, otherwise plain text. Default `FALSE`.
#' @param facet Logical; draw one panel per source dataset. Default `FALSE`.
#' @param jitter Amount of random displacement, in degrees, applied to points
#'   so that populations at identical coordinates do not hide each other.
#'   Default `0` (no jitter).
#' @param pad Degrees of margin added around the plotted points when setting
#'   the map extent. Ignored when `bbox` is given. Default `5`.
#' @return A ggplot object. The plotted populations, one row each, are in its
#'   `$data` element, with the columns returned by [get_pop_info()].
#' @examples
#' \donttest{
#' # named populations; names can be codes, labels or alternative labels
#' plot_population_map(c("Yoruba", "Mandenka", "Biaka", "LWK"))
#'
#' # all present-day populations in a region, compared across datasets
#' plot_population_map(region = "Africa", temporal = "modern", facet = TRUE)
#'
#' # ancient and modern AADR populations in a box around Britain
#' plot_population_map(bbox = c(-11, 2, 49, 61), dataset = "AADR")
#'
#' # the plotted table, for choosing datasets
#' p <- plot_population_map(region = "Oceania")
#' p$data[, c("pop", "population_label", "source_dataset", "n_samples")]
#' }
#' @importFrom ggplot2 .data
#' @export
plot_population_map <- function(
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
) {

  location <- match.arg(location)

  if (!is.null(bbox)) {
    if (!is.numeric(bbox) || length(bbox) != 4 || anyNA(bbox) ||
        bbox[1] >= bbox[2] || bbox[3] >= bbox[4]) {
      stop("`bbox` must be c(lon_min, lon_max, lat_min, lat_max) with min < max.")
    }
  }
  if (!is.numeric(jitter) || length(jitter) != 1 || jitter < 0) {
    stop("`jitter` must be a single non-negative number of degrees.")
  }

  pop_info <- get_pop_info(dataset = dataset, temporal = temporal,
                           location = location)

  # --- select by name -------------------------------------------------------
  if (!is.null(populations)) {
    if (is.data.frame(populations)) {
      if (!"pop" %in% names(populations)) {
        stop("A data frame passed as `populations` needs a `pop` column.")
      }
      wanted <- unique(populations$pop)
      keep <- pop_info$pop %in% wanted
      matched <- wanted[wanted %in% pop_info$pop]
    } else if (is.character(populations)) {
      wanted <- unique(populations)
      alt <- strsplit(ifelse(is.na(pop_info$population_alt), "",
                             pop_info$population_alt), "|", fixed = TRUE)
      hit <- function(name) {
        pop_info$pop == name | pop_info$population_label %in% name |
          vapply(alt, function(a) name %in% a, logical(1))
      }
      hits <- lapply(wanted, hit)
      keep <- Reduce(`|`, hits, rep(FALSE, nrow(pop_info)))
      matched <- wanted[vapply(hits, any, logical(1))]
    } else {
      stop("`populations` must be a character vector or a data frame with a `pop` column.")
    }
    unmatched <- setdiff(wanted, matched)
    if (length(unmatched) > 0) {
      warning("No population found for: ", paste(unmatched, collapse = ", "),
              if (!is.null(dataset) || !is.null(temporal))
                " (with the `dataset`/`temporal` filters applied)",
              ". See get_pop_info() for available codes and labels.",
              call. = FALSE)
    }
    pop_info <- pop_info[keep, , drop = FALSE]
  }

  # --- select by region -----------------------------------------------------
  if (!is.null(region)) {
    known <- sort(unique(stats::na.omit(get_pop_info()$region)))
    bad <- setdiff(region, known)
    if (length(bad) > 0) {
      warning("Unknown region(s): ", paste(bad, collapse = ", "),
              ". Available: ", paste(known, collapse = ", "), call. = FALSE)
    }
    if (any(is.na(pop_info$region))) {
      message("AADR populations have no `region` label and are not matched ",
              "by `region`; use `bbox` to include them.")
    }
    pop_info <- pop_info[pop_info$region %in% region, , drop = FALSE]
  }

  # --- drop populations without coordinates ---------------------------------
  no_coord <- is.na(pop_info$lat) | is.na(pop_info$lon)
  if (any(no_coord)) {
    dropped <- pop_info$pop[no_coord]
    warning(sum(no_coord), " population(s) have no ", location,
            " coordinates and are not plotted: ",
            paste(utils::head(dropped, 10), collapse = ", "),
            if (length(dropped) > 10) ", ...",
            if (location == "origin")
              ". Try location = \"sampling\" to map where they were sampled.",
            call. = FALSE)
    pop_info <- pop_info[!no_coord, , drop = FALSE]
  }

  # --- select by bounding box -----------------------------------------------
  if (!is.null(bbox)) {
    pop_info <- pop_info[pop_info$lon >= bbox[1] & pop_info$lon <= bbox[2] &
                           pop_info$lat >= bbox[3] & pop_info$lat <= bbox[4], ,
                         drop = FALSE]
  }

  if (nrow(pop_info) == 0) {
    stop("No populations with coordinates match the selection.")
  }
  rownames(pop_info) <- NULL

  # --- plot coordinates (jittered copies; the stored lat/lon are untouched) --
  pop_info$plot_lon <- pop_info$lon
  pop_info$plot_lat <- pop_info$lat
  if (jitter > 0) {
    pop_info$plot_lon <- pop_info$plot_lon + stats::runif(nrow(pop_info), -jitter, jitter)
    pop_info$plot_lat <- pop_info$plot_lat + stats::runif(nrow(pop_info), -jitter, jitter)
  }

  # --- map extent -------------------------------------------------------------
  if (!is.null(bbox)) {
    xlim <- bbox[1:2]
    ylim <- bbox[3:4]
  } else {
    xlim <- range(pop_info$plot_lon) + c(-pad, pad)
    ylim <- range(pop_info$plot_lat) + c(-pad, pad)
    xlim <- pmin(pmax(xlim, -180), 180)
    ylim <- pmin(pmax(ylim, -90), 90)
  }

  world <- ggplot2::map_data("world")

  p <- ggplot2::ggplot(pop_info) +
    ggplot2::geom_polygon(
      data = world,
      ggplot2::aes(x = .data$long, y = .data$lat, group = .data$group),
      fill = "grey92", colour = "grey70", linewidth = 0.2
    ) +
    ggplot2::geom_point(
      ggplot2::aes(x = .data$plot_lon, y = .data$plot_lat,
                   fill = .data$source_dataset, size = .data$n_samples,
                   shape = .data$temporal),
      colour = "grey20", alpha = 0.8, stroke = 0.3
    ) +
    ggplot2::scale_shape_manual(values = c(modern = 21, ancient = 24),
                                drop = TRUE) +
    ggplot2::scale_size_area(max_size = 6) +
    ggplot2::coord_quickmap(xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::labs(x = "Longitude", y = "Latitude", fill = "Dataset",
                  size = "Samples", shape = "Age") +
    ggplot2::guides(fill = ggplot2::guide_legend(
      override.aes = list(shape = 21, size = 4)
    )) +
    ggplot2::theme_bw() +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = "aliceblue"),
                   panel.grid = ggplot2::element_blank())

  if (isTRUE(labels)) {
    label_aes <- ggplot2::aes(x = .data$plot_lon, y = .data$plot_lat,
                              label = .data$population_label)
    if (requireNamespace("ggrepel", quietly = TRUE)) {
      p <- p + ggrepel::geom_text_repel(label_aes, size = 3, max.overlaps = 30)
    } else {
      p <- p + ggplot2::geom_text(label_aes, size = 3, vjust = -0.8,
                                  check_overlap = TRUE)
    }
  }

  if (isTRUE(facet)) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$source_dataset))
  }

  p
}
