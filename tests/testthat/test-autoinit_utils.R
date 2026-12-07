test_that("ai_map maps the nlmixr2autoinit table to builder parameters", {
  tab <- data.frame(Parameters = c("Ka","CL","Vd","Vc(2CMPT)","Vp(2CMPT)","Q(2CMPT)"),
                    Values = c(NA, 0.5, 12, 8, 20, 1.5))
  m1 <- shinyMixR:::ai_map(tab, 1)
  expect_equal(m1, list(cl = 0.5, v = 12))
  m2 <- shinyMixR:::ai_map(tab, 2)
  expect_equal(names(m2), c("cl", "v", "q", "vp"))
  expect_equal(m2$v, 8)
})
