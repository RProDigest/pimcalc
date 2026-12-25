test_that("the browser download script is only added in webR", {
  expect_null(browser_download_fix())
  tag <- browser_download_fix(force = TRUE)
  expect_s3_class(tag, "shiny.tag")
  expect_match(as.character(tag), "shiny-download-link", fixed = TRUE)
  expect_match(as.character(tag), "createObjectURL", fixed = TRUE)
})
