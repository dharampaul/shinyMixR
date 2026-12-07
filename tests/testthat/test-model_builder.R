test_that("generated model code is valid R for all structures", {
  for(nc in 1:3) for(ab in c("fo", "iv")) for(sv in c("lin", "ode")) for(er in c("add", "prop", "comb", "lnorm")){
    code <- mb_code(list(name = "run2", data = "theo_sd", desc = "test", ref = "run1", est = "saem", ncmt = nc, abs = ab, solver = sv, err = er))
    expect_silent(parse(text = code))
    expect_match(code[1], "^run2 <- function")
    expect_true(any(grepl("ini\\(\\{", code)) && any(grepl("model\\(\\{", code)))
  }
})

test_that("model code has the expected content", {
  code <- mb_code(list(name = "run3", data = "d", ncmt = 2, abs = "fo", solver = "lin", err = "comb", bsv = c("cl", "v"), init = list(cl = 5)))
  expect_true("    tcl <- log(5)" %in% code)
  expect_true("    eta.cl ~ 0.3" %in% code)
  expect_false(any(grepl("eta.q", code)))
  expect_true("    linCmt() ~ add(add.err) + prop(prop.err)" %in% code)
  ode <- mb_code(list(name = "run4", data = "d", ncmt = 3, abs = "iv", solver = "ode", err = "add"))
  expect_true(any(grepl("d/dt\\(periph2\\)", ode)))
  expect_false(any(grepl("depot", ode)))
  expect_equal(mb_params(2, "iv"), c("cl", "v", "q", "vp"))
})

test_that("the generated model is read by get_meta", {
  f <- tempfile(pattern = "run2", fileext = ".r")
  nm <- sub("\\.r$", "", basename(f))
  writeLines(mb_code(list(name = nm, data = "theo_sd", desc = "x", ref = "run1", est = "focei", ncmt = 1, abs = "fo", solver = "lin", err = "add")), f)
  meta <- get_meta(f)
  expect_equal(meta$data, "theo_sd")
  expect_equal(meta$est, "focei")
  expect_equal(meta$ref, "run1")
})
