test_that("rp_safe_name makes safe file names", {
  expect_equal(shinyMixR:::rp_safe_name("run 1 / final"), "run_1_final")
  expect_equal(shinyMixR:::rp_safe_name("  "), "report")
})
test_that("rp_models lists models with a saved fit", {
  d <- tempfile(); dir.create(file.path(d, "shinyMixR"), recursive = TRUE)
  file.create(file.path(d, "shinyMixR", c("run2.res.rds", "run1.res.rds", "run1.ressum.rds")))
  expect_equal(shinyMixR:::rp_models(d), c("run1", "run2"))
})
test_that("rp_pages converts the pages input", {
  expect_equal(shinyMixR:::rp_pages("all"), "all")
  expect_equal(shinyMixR:::rp_pages(""), "all")
  expect_equal(shinyMixR:::rp_pages("1:3"), 1:3)
  expect_equal(shinyMixR:::rp_pages("1, 2,5"), c(1L, 2L, 5L))
  expect_error(shinyMixR:::rp_pages("a"))
})

test_that("rp_split splits comma separated column names", {
  expect_equal(shinyMixR:::rp_split("SEX, IND ,"), c("SEX", "IND"))
  expect_equal(shinyMixR:::rp_split(""), character(0))
})
