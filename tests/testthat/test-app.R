test_that("plot is a plotly widget", {
  f <- c(930, 955)
  b <- parse_bands("880-915")
  p <- pim_hits(pim_products(f, bandwidth = 5), b)
  expect_s3_class(pim_plot(p, f, 5, b), "plotly")
  o <- parse_bands("GNSS L1: 1559-1610")
  expect_s3_class(pim_plot(pim_hits(p, b, o), f, 5, b, o), "plotly")
})

test_that("server computes products and exports CSV", {
  shiny::testServer(pimcalc_server, {
    session$setInputs(carriers = "930, 955", bandwidth = "5", orders = c("3", "5"),
                      family = "near", bands = "880-915", preset = NULL)
    r <- result()
    expect_true(r$ok)
    expect_equal(nrow(r$products), 4)
    expect_equal(output$n_hits, "2")
    expect_equal(output$lowest_hit, "IM3")
    csv <- utils::read.csv(output$export)
    expect_equal(nrow(csv), 4)
    expect_true("in_band" %in% names(csv))
    expect_true(all(c("in_other", "other_band") %in% names(csv)))
    expect_equal(output$n_other, "0")

    session$setInputs(carriers = "1842.5, 2110", orders = "3", bands = "1710-1785",
                      other_bands = "GNSS L1: 1559-1610")
    expect_equal(output$n_other, "1")
    expect_equal(output$lowest_hit, "IM3")
    csv <- utils::read.csv(output$export)
    expect_equal(sum(csv$in_other), 1)
    expect_match(csv$other_band[csv$in_other], "GNSS L1")

    session$setInputs(carriers = "930, 955", bandwidth = "5", orders = c("3", "5"),
                      bands = "880-915", other_bands = "")

    session$setInputs(carriers = "930, abc")
    expect_false(result()$ok)
    expect_match(result()$message, "abc")
  })
})

test_that("ui builds", {
  expect_s3_class(pimcalc_ui(), "shiny.tag.list")
})

test_that("other receiver presets turn into named bands", {
  txt <- other_band_text(c("gnss:1", "gnss:2", "fdd:8"))
  expect_equal(txt, c("GNSS L1/E1/B1/G1: 1559-1610", "GNSS L5/E5/B2: 1164-1215",
                      "Band 8 uplink: 880-915"))
  b <- parse_bands(paste(txt, collapse = "; "))
  expect_equal(b$name, c("GNSS L1/E1/B1/G1", "GNSS L5/E5/B2", "Band 8 uplink"))
})
