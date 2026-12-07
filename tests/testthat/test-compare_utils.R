mkpart <- function(est, rse, names = c("tcl", "tv")){
  data.frame(Estimate = est, `%RSE` = rse, `BSV(CV%)` = c(30, NA)[seq_along(est)], row.names = names, check.names = FALSE)
}
proj <- list(
  run1 = list(modeleval = list(meta = list(est = "saem", data = "d")),
              results = list(OBJF = 100, CONDNR = 10, tottime = 5, partbl = mkpart(c(1, 2), c(10, 20)))),
  run2 = list(modeleval = list(meta = list(est = "saem", data = "d")),
              results = list(OBJF = 90, CONDNR = 20, tottime = 7, partbl = mkpart(c(1.2, 2), c(8, 25), c("lcl", "lv")))),
  run3 = list(modeleval = list(meta = list(est = "focei", data = "d")),
              results = list(OBJF = 95, partbl = mkpart(c(1, 2, 3), c(5, 5, 5), c("tcl", "tv", "tka")))),
  meta = list()
)

test_that("parameter names are matched ignoring a leading t or l", {
  expect_equal(cmp_key(c("tcl", "lcl", "tka", "add.err", "theta1")), c("cl", "cl", "ka", "add.err", "theta1"))
})

test_that("summary has deltas, LRT and comparability", {
  s <- cmp_summary(proj, c("run1", "run2", "run3"), "run1", tempdir())
  expect_equal(s$Model, c("run1", "run2", "run3"))
  expect_equal(s$dOFV, c(0, -10, -5))
  expect_true(all(is.na(s$npar)))            # no fit files, so no npar/AIC/BIC
  expect_equal(s$Comparable, c("reference", "yes", "check method/data"))
})

test_that("parameter table puts models side by side", {
  p <- cmp_params(proj, c("run1", "run2", "run3"), "run1")
  expect_equal(nrow(p), 3)                   # cl, v, ka
  expect_true(all(c("run1", "run2", "run3", "run2 diff% vs run1") %in% names(p)))
  expect_equal(p$run2[1], 1.2)
  expect_equal(p[["run2 diff% vs run1"]][1], 20)
  expect_true(is.na(p$run1[3]))              # ka only in run3
  p2 <- cmp_params(proj, c("run1", "run2"), "run1", keymatch = FALSE)
  expect_equal(nrow(p2), 4)                  # tcl, tv, lcl, lv do not match
})
