test_that("plot is a plotly widget", {
  f <- c(930, 955)
  b <- parse_bands("880-915")
  p <- pim_hits(pim_products(f, bandwidth = 5), b)
  expect_s3_class(pim_plot(p, f, 5, b), "plotly")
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

    session$setInputs(carriers = "930, abc")
    expect_false(result()$ok)
    expect_match(result()$message, "abc")
  })
})

test_that("ui builds", {
  expect_s3_class(pimcalc_ui(), "shiny.tag.list")
})
