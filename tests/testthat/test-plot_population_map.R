test_that("plot_population_map returns a ggplot of the named populations", {
  p <- plot_population_map(c("Yoruba", "LWK", "Mandenka"))
  expect_s3_class(p, "ggplot")
  expect_true(all(c("YRI", "YorubaHGDP", "LWK") %in% p$data$pop))
  expect_true(all(c("lat", "lon", "source_dataset", "n_samples") %in% names(p$data)))
})

test_that("plot_population_map matches codes, labels and alternative labels", {
  by_code <- plot_population_map("GBR", dataset = "KGP")$data
  by_alt <- plot_population_map("English", dataset = "KGP")$data
  expect_equal(by_code$pop, "GBR")
  expect_true("GBR" %in% by_alt$pop)
})

test_that("plot_population_map accepts a get_pop_info() data frame", {
  pops <- get_pop_info(dataset = "HGDP", region = "Oceania")
  p <- plot_population_map(pops)
  expect_setequal(p$data$pop, pops$pop[!is.na(pops$lat)])
})

test_that("plot_population_map plots every population in a region", {
  p <- suppressMessages(plot_population_map(region = "Oceania"))
  expected <- get_pop_info(region = "Oceania")
  expected <- expected[!is.na(expected$lat), ]
  expect_setequal(p$data$pop, expected$pop)
  expect_true(all(p$data$region == "Oceania"))
})

test_that("plot_population_map tells the user region misses AADR", {
  expect_message(
    suppressWarnings(plot_population_map(region = "Europe")), "bbox"
  )
})

test_that("plot_population_map selects by bounding box, including AADR", {
  bbox <- c(-11, 2, 49, 61)
  p <- suppressWarnings(plot_population_map(bbox = bbox, dataset = "AADR"))
  expect_true(nrow(p$data) > 0)
  expect_true(all(p$data$lon >= bbox[1] & p$data$lon <= bbox[2]))
  expect_true(all(p$data$lat >= bbox[3] & p$data$lat <= bbox[4]))
})

test_that("plot_population_map warns about, and drops, missing coordinates", {
  expect_warning(p <- plot_population_map(c("ACB", "YRI"), dataset = "KGP"), "ACB")
  expect_equal(p$data$pop, "YRI")
  # ACB has a sampling location, so it is kept when mapping sampling sites
  p <- plot_population_map(c("ACB", "YRI"), dataset = "KGP",
                           location = "sampling")
  expect_setequal(p$data$pop, c("ACB", "YRI"))
})

test_that("plot_population_map warns about unmatched names", {
  expect_warning(plot_population_map(c("YRI", "Atlantean")), "Atlantean")
})

test_that("plot_population_map errors when nothing matches or input is bad", {
  expect_error(suppressWarnings(plot_population_map("Atlantean")),
               "No populations")
  expect_error(plot_population_map(bbox = c(10, 0, 0, 10)), "bbox")
  expect_error(plot_population_map(populations = 1:3), "populations")
})

test_that("plot_population_map jitter leaves the stored coordinates alone", {
  set.seed(1)
  p <- plot_population_map("Yoruba", jitter = 1)
  expect_false(isTRUE(all.equal(p$data$plot_lon, p$data$lon)))
  expect_true(all(abs(p$data$plot_lon - p$data$lon) <= 1))
})

test_that("plot_population_map builds with labels and facets", {
  p <- plot_population_map(c("Yoruba", "French"), labels = TRUE, facet = TRUE)
  expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")
})
