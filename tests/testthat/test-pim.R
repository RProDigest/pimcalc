test_that("two-tone products follow the textbook formulas", {
  f1 <- 930
  f2 <- 955
  p <- pim_products(c(f1, f2), orders = c(3, 5, 7, 9))
  expect_equal(p$centre_mhz[p$product == "2f1 - f2"], 2 * f1 - f2)
  expect_equal(p$centre_mhz[p$product == "2f2 - f1"], 2 * f2 - f1)
  expect_equal(p$centre_mhz[p$product == "3f1 - 2f2"], 3 * f1 - 2 * f2)
  expect_equal(p$centre_mhz[p$product == "3f2 - 2f1"], 3 * f2 - 2 * f1)
  expect_equal(p$centre_mhz[p$product == "4f1 - 3f2"], 4 * f1 - 3 * f2)
  expect_equal(p$centre_mhz[p$product == "5f2 - 4f1"], 5 * f2 - 4 * f1)
  expect_equal(nrow(p), 8)
  expect_equal(as.vector(table(p$order)), c(2, 2, 2, 2))
})

test_that("bandwidth spreads each product by the sum of |c| times bandwidth", {
  p <- pim_products(c(930, 955), bandwidth = c(5, 10), orders = 3)
  im <- p[p$product == "2f1 - f2", ]
  expect_equal(im$width_mhz, 2 * 5 + 10)
  expect_equal(im$low_mhz, 905 - 10)
  expect_equal(im$high_mhz, 905 + 10)
})

test_that("three carriers give the f1 + f2 - f3 family", {
  p <- pim_products(c(1805, 1850, 1870), orders = 3)
  expect_true("f1 + f2 - f3" %in% p$product)
  expect_equal(p$centre_mhz[p$product == "f1 + f2 - f3"], 1805 + 1850 - 1870)
  expect_true(all(p$order == 3))
})

test_that("near family has no even orders; all family adds sums", {
  expect_equal(nrow(pim_products(c(900, 950), orders = c(2, 4))), 0)
  p <- pim_products(c(900, 950), orders = 2:3, family = "all")
  expect_true(all(c("f2 - f1", "f1 + f2", "2f1 + f2", "f1 + 2f2") %in% p$product))
  expect_false(any(c("2f1", "3f1") %in% p$product))
  h <- pim_products(c(900, 950), orders = 3, family = "all", harmonics = TRUE)
  expect_true(all(c("3f1", "3f2") %in% h$product))
})

test_that("products are positive and unique", {
  p <- pim_products(c(700, 2100), orders = 3:9, family = "all")
  expect_true(all(p$centre_mhz > 0))
  expect_false(anyDuplicated(p$product) > 0)
})

test_that("bad input gives clear errors", {
  expect_error(pim_products(900), "between 2 and 4")
  expect_error(pim_products(c(900, -1)), "positive")
  expect_error(pim_products(c(900, 950), bandwidth = c(1, 2, 3)), "one per carrier")
  expect_error(pim_products(c(900, 950), orders = 11), "between 2 and 9")
})

test_that("bands are read from text and hits are found by overlap", {
  b <- parse_bands("880-915; 1710 - 1785,\n 703-748")
  expect_equal(b$low_mhz, c(880, 1710, 703))
  expect_equal(b$high_mhz, c(915, 1785, 748))
  expect_equal(nrow(parse_bands("")), 0)
  expect_error(parse_bands("880 to 915"), "low-high")

  p <- pim_hits(pim_products(c(930, 955), bandwidth = 5), parse_bands("880-915"))
  expect_equal(p$product[p$in_band], c("2f1 - f2", "3f1 - 2f2"))
  # 3f1 - 2f2 is centred at 880 but only its spread reaches past 880
  tone <- pim_hits(pim_products(c(930, 955)), parse_bands("881-915"))
  expect_equal(tone$product[tone$in_band], "2f1 - f2")
  expect_false(any(pim_hits(pim_products(c(930, 955)), parse_bands(""))$in_band))
})

test_that("fdd_bands has consistent edges", {
  b <- fdd_bands()
  expect_true(all(b$ul_high > b$ul_low & b$dl_high > b$dl_low))
})

test_that("bands can carry names", {
  b <- parse_bands("GNSS L1: 1559-1610; 890-900; Operator B: 1720 - 1740")
  expect_equal(b$name, c("GNSS L1", "890-900", "Operator B"))
  expect_equal(b$band, c("1559-1610", "890-900", "1720-1740"))
  expect_equal(b$low_mhz, c(1559, 890, 1720))
  expect_error(parse_bands("GNSS: L1"), "Could not read")
})

test_that("other receive bands are flagged apart from the own uplink", {
  p <- pim_products(c(1842.5, 2110), bandwidth = 5, orders = 3)
  h <- pim_hits(p, parse_bands("1710-1785"), parse_bands("GNSS L1: 1559-1610"))
  i <- which(h$product == "2f1 - f2")
  expect_equal(h$centre_mhz[i], 1575)
  expect_true(h$in_other[i])
  expect_false(h$in_band[i])
  expect_equal(h$other_band[i], "GNSS L1 (1559-1610)")
  h0 <- pim_hits(p, parse_bands("1710-1785"))
  expect_false(any(h0$in_other))
  expect_true(all(h0$other_band == ""))
})

test_that("GNSS presets match the RNSS bands", {
  g <- gnss_bands()
  expect_equal(g$band[1:2], c("1559-1610", "1164-1215"))
  expect_true(all(g$low_mhz < g$high_mhz))
  expect_true(1575.42 > g$low_mhz[3] && 1575.42 < g$high_mhz[3])
  expect_true(1176.45 > g$low_mhz[4] && 1176.45 < g$high_mhz[4])
})
