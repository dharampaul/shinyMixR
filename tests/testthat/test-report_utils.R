test_that("rp_safe_name makes safe file names", {
  expect_equal(shinyMixR:::rp_safe_name("run 1 / final"), "run_1_final")
  expect_equal(shinyMixR:::rp_safe_name("  "), "report")
})
test_that("rp_models lists models with a saved fit", {
  d <- tempfile(); dir.create(file.path(d, "shinyMixR"), recursive = TRUE)
  file.create(file.path(d, "shinyMixR", c("run2.res.rds", "run1.res.rds", "run1.ressum.rds")))
  expect_equal(shinyMixR:::rp_models(d), c("run1", "run2"))
})
