raw <- data.frame(SUBJ = c(1, 1, 1, 2, 2), HR = c("0", "1", "2", "0", "1"), CONC = c(".", "5.1", "3.2", ".", "4.0"),
                  DOSE = c(100, 0, 0, 100, 0), stringsAsFactors = FALSE)

test_that("steps are replayed in order", {
  steps <- list(
    list(type = "na", cols = "CONC", values = "."),
    list(type = "numeric", cols = "HR"),
    list(type = "derive", name = "EVID", expr = "ifelse(DOSE > 0, 1, 0)"),
    list(type = "filter", expr = "EVID == 1 | !is.na(CONC)"),
    list(type = "rename", from = "SUBJ", to = "ID"),
    list(type = "sort", cols = c("ID", "HR"))
  )
  res <- dm_apply_steps(raw, steps)
  expect_null(res$error)
  expect_equal(nrow(res$data), 5)
  expect_true(is.numeric(res$data$CONC))
  expect_true("ID" %in% names(res$data))
})

test_that("a failing step is reported and the data before it are kept", {
  res <- dm_apply_steps(raw, list(list(type = "drop", cols = "CONC"), list(type = "numeric", cols = "CONC")))
  expect_equal(res$failed, 2)
  expect_match(res$error, "Step 2")
  expect_false("CONC" %in% names(res$data))
})

test_that("cell edits keep the column type", {
  res <- dm_apply_steps(raw, list(list(type = "edit", row = 1, col = "DOSE", value = "50")))
  expect_equal(res$data$DOSE[1], 50)
  res <- dm_apply_steps(raw, list(list(type = "edit", row = 1, col = "DOSE", value = "abc")))
  expect_false(is.null(res$error))
})

test_that("column mapping renames and protects existing standard names", {
  df  <- data.frame(SUBJ = 1:2, ID = c("a", "b"), HR = c(0, 1))
  out <- dm_map_columns(df, c(ID = "SUBJ", TIME = "HR", DV = ""))
  expect_equal(names(out), c("ID", "ID_orig", "TIME"))
  expect_equal(dm_guess_map(c("USUBJID", "Hours", "Conc"))[c("ID", "TIME", "DV")], c(ID = "USUBJID", TIME = "Hours", DV = "Conc"))
})

test_that("checks find the usual problems", {
  ok <- data.frame(ID = c(1, 1, 2), TIME = c(0, 1, 0), DV = c(NA, 2, NA), AMT = c(100, 0, 100), EVID = c(1, 0, 1))
  expect_false(any(dm_check(ok)$Status == "error"))
  bad <- data.frame(ID = c(1, 1), TIME = c(1, 0), DV = c("a", "b"))
  ck  <- dm_check(bad)
  expect_true(any(ck$Status == "error"))
  expect_true(any(grepl("decreases", ck$Detail)))
  expect_true(any(dm_check(data.frame(ID = 1, TIME = 0))$Status == "error"))
})

test_that("files are read and a script is generated", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("ID;TIME;DV", "1;0;.", "1;1;2,5"), f)
  expect_equal(dm_guess_sep(f), ";")
  d <- dm_read(f, na = c("", "."))
  expect_equal(names(d), c("ID", "TIME", "DV"))
  expect_true(is.na(d$DV[1]))
  r <- tempfile(fileext = ".rds"); saveRDS(raw, r)
  expect_equal(dm_read(r), raw)
  expect_error(dm_read("x.docx"), "Unsupported")
  sc <- dm_script(list(list(type = "numeric", cols = "HR")), list(name = "a.csv", na = c("", "."), sep = ";"), c(ID = "SUBJ", TIME = ""), "a")
  expect_true(any(grepl("read.table", sc)))
  expect_true(any(grepl("saveRDS", sc)))
  # the script has to be valid R code
  expect_silent(parse(text = sc))
  expect_equal(dm_safe_name("1 my-file"), "d_1_my_file")
})

test_that("the generated script reproduces the transformed data", {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(raw, f, row.names = FALSE)
  steps <- list(list(type = "na", cols = "CONC", values = "."),
                list(type = "filter", expr = "!is.na(CONC)"),
                list(type = "derive", name = "ID", expr = "SUBJ"))
  src   <- list(name = f, na = c("", "NA"), sep = ",")
  exp   <- dm_apply_steps(dm_read(f, na = src$na, sep = ","), steps)$data
  sc    <- dm_script(steps, src, c(ID = "", TIME = "HR"), "tmpout")
  sc    <- sub("saveRDS\\(df.*$", "", sc)
  env   <- new.env()
  eval(parse(text = sc), envir = env)
  exp   <- dm_map_columns(exp, c(TIME = "HR"))
  expect_equal(unname(as.list(env$df)), unname(as.list(exp)))
  expect_equal(names(env$df), names(exp))
})
