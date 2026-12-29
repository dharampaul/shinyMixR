dat <- data.frame(ID = rep(c(10, 2, 1), each = 5),
                  TIME = rep(c(0, 0.5, 1, 2, 4), 3),
                  DV = c(0, 5, 3, 1, 0.5,  0, 6, 4, 2, 1,  0, 4, 3, 1, NA),
                  EVID = rep(c(1, 0, 0, 0, 0), 3), ARM = rep(c("A", "A", "B"), each = 5))

test_that("only observation records with values are kept and subjects are ordered numerically", {
  res <- shinyMixR:::spag_prep(dat, "ID", "TIME", "DV")
  expect_equal(nrow(res), 11)
  expect_equal(levels(res$ID), c("1", "2", "10"))
  expect_false(any(is.na(res$DV)))
})

test_that("EVID is ignored when records are not restricted, MDV is used without EVID", {
  expect_equal(nrow(shinyMixR:::spag_prep(dat, "ID", "TIME", "DV", obs_only = FALSE)), 14)
  d2 <- dat; d2$EVID <- NULL; d2$MDV <- rep(c(1, 0, 0, 0, 0), 3)
  expect_equal(nrow(shinyMixR:::spag_prep(d2, "ID", "TIME", "DV")), 11)
})

test_that("subset and log scale remove records and report the number", {
  res <- shinyMixR:::spag_prep(dat, "ID", "TIME", "DV", obs_only = FALSE, subset = "ARM == 'A'", log_y = TRUE)
  expect_equal(unique(as.character(res$ID)), c("2", "10"))
  expect_equal(attr(res, "dropped_log"), 2)
  expect_error(shinyMixR:::spag_prep(dat, "ID", "TIME", "DV", subset = "NOPE > 1"), "Subset expression failed")
  expect_error(shinyMixR:::spag_prep(dat, "ID", "TIME", "XX"), "not found")
  expect_error(shinyMixR:::spag_prep(dat, "ID", "TIME", "DV", subset = "ID > 100"), "No records")
})

test_that("plots are built for both layouts", {
  d <- shinyMixR:::spag_prep(dat, "ID", "TIME", "DV")
  p1 <- shinyMixR:::spag_plot(d, "ID", "TIME", "DV", colour = "ARM", layout = "all")
  p2 <- shinyMixR:::spag_plot(d, "ID", "TIME", "DV", layout = "each", ncol = 2, log_y = TRUE)
  expect_s3_class(p1, "ggplot"); expect_s3_class(p2, "ggplot")
  expect_null(p1$facet$params$facets)           # one graph
  expect_false(is.null(p2$facet$params$facets)) # panels per subject
  expect_error(shinyMixR:::spag_plot(d, "ID", "TIME", "DV", points = FALSE, lines = FALSE))
})

test_that("several subjects can share a panel", {
  d  <- shinyMixR:::spag_prep(dat, "ID", "TIME", "DV")
  p3 <- shinyMixR:::spag_plot(d, "ID", "TIME", "DV", layout = "group", panel = "ARM")
  expect_s3_class(p3, "ggplot")
  expect_equal(nlevels(p3$data$ARM), 2)                  # two panels (arms A and B)
  expect_equal(nlevels(p3$data$.spagroup), 3)            # three subject lines
  expect_true(!is.null(p3$mapping$colour))               # subjects get a colour when none is chosen
  expect_error(shinyMixR:::spag_plot(d, "ID", "TIME", "DV", layout = "group"), "Select the column")
  expect_error(shinyMixR:::spag_plot(d, "ID", "TIME", "DV", layout = "group", panel = "NOPE"), "Select the column")
  # same subject IDs in two panels remain separate lines
  d2 <- rbind(d, transform(d, ARM = "C")); p4 <- shinyMixR:::spag_plot(d2, "ID", "TIME", "DV", layout = "group", panel = "ARM")
  expect_equal(nlevels(p4$data$.spagroup), 6)
})

test_that("height grows with the number of panel rows", {
  expect_equal(shinyMixR:::spag_height("all", 24, height = 500), 500)
  expect_equal(shinyMixR:::spag_height("each", 24, ncol = 4, height = 500, panel_height = 220), 6 * 220 + 60)
  expect_equal(shinyMixR:::spag_height("each", 3, NA, 500, 220), 500)
  expect_equal(shinyMixR:::spag_height("group", 8, ncol = 2, height = 500, panel_height = 300), 4 * 300 + 60)
})
