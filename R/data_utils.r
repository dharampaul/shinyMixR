#------------------------------------------ data_utils ------------------------------------------
# Helper functions for the Data tab (module_data). Everything in here is plain R (no shiny)
# so it can be tested without the app. A transformation is a list of "steps"; every step is a list
# with a `type` element and the arguments for that type. Steps are replayed in order on the raw data.

# file extensions that can be read by dm_read
dm_exts <- c("csv", "tsv", "txt", "xlsx", "xls", "xpt", "sas7bdat", "rds")

# standard (NONMEM style) column names that can be mapped
dm_std_cols <- c("ID", "TIME", "DV", "AMT", "EVID", "CMT", "MDV", "RATE", "II", "ADDL", "SS")

# possible names in source data for the standard columns (lower case, used for the automatic guess)
dm_aliases <- list(
  ID   = c("id", "usubjid", "subjid", "subj", "subject", "patid"),
  TIME = c("time", "tad", "hours", "hour", "hr", "ntime", "atptn"),
  DV   = c("dv", "conc", "cp", "y", "aval", "result", "value", "lbstresn"),
  AMT  = c("amt", "dose", "exdose"),
  EVID = c("evid"),
  CMT  = c("cmt", "cmtn"),
  MDV  = c("mdv"),
  RATE = c("rate"),
  II   = c("ii"),
  ADDL = c("addl"),
  SS   = c("ss")
)

#' Check if an optional package is available and stop with a clear message if not
#' @param pkg character with the package name
#' @return invisible TRUE
#' @keywords internal
dm_need <- function(pkg){
  if(!requireNamespace(pkg, quietly = TRUE)) stop("Package '", pkg, "' is needed to read this file type, please install it", call. = FALSE)
  invisible(TRUE)
}

#' Guess the delimiter of a text file
#' @param path character with the path of the file
#' @return a single character (the separator)
#' @keywords internal
dm_guess_sep <- function(path){
  l1   <- readLines(path, n = 1, warn = FALSE)
  cand <- c(",", ";", "\t", "|")
  cnt  <- vapply(cand, function(s) lengths(regmatches(l1, gregexpr(s, l1, fixed = TRUE))), numeric(1))
  if(all(cnt == 0)) return(",")
  cand[which.max(cnt)]
}

#' Read a data file of one of the supported types
#'
#' @param path character with the path to the file
#' @param ext character with the file extension (defaults to the extension of `path`)
#' @param sheet sheet name or number for excel files
#' @param na character vector with strings that should be read as missing
#' @param sep field separator for text files, "auto" tries to detect it
#' @return a data.frame
#' @keywords internal
dm_read <- function(path, ext = tolower(tools::file_ext(path)), sheet = 1, na = c("", "NA", "."), sep = "auto"){
  ext <- tolower(ext)
  df <- switch(ext,
    rds = readRDS(path),
    csv = , tsv = , txt = {
      if(identical(sep, "auto")) sep <- if(ext == "tsv") "\t" else dm_guess_sep(path)
      utils::read.table(path, header = TRUE, sep = sep, na.strings = na, quote = "\"", comment.char = "",
                        stringsAsFactors = FALSE, check.names = FALSE, fill = TRUE, strip.white = TRUE)
    },
    xlsx = , xls = {dm_need("readxl"); readxl::read_excel(path, sheet = sheet, na = na)},
    xpt = {dm_need("haven"); haven::read_xpt(path)},
    sas7bdat = {dm_need("haven"); haven::read_sas(path)},
    stop("Unsupported file type: ", ext, call. = FALSE)
  )
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  # remove labels/classes that haven adds, they confuse nlmixr2 and DT
  df[] <- lapply(df, function(x){
    if(inherits(x, "haven_labelled")) x <- haven::zap_labels(x)
    attr(x, "label") <- NULL
    attr(x, "format.sas") <- NULL
    x
  })
  df
}

#' R code that reads the source file (used in the generated script)
#' @param src list with `name` (file name), `sheet`, `na` and `sep`
#' @return character with one line of R code
#' @keywords internal
dm_read_code <- function(src){
  ext <- tolower(tools::file_ext(src$name))
  nas <- deparse(src$na)
  switch(ext,
    rds = sprintf("df <- readRDS(%s)", deparse(src$name)),
    csv = , tsv = , txt = {
      sep <- if(is.null(src$sep) || identical(src$sep, "auto")) "," else src$sep
      sprintf("df <- read.table(%s, header = TRUE, sep = %s, na.strings = %s, quote = \"\\\"\", comment.char = \"\", stringsAsFactors = FALSE, check.names = FALSE, fill = TRUE, strip.white = TRUE)",
              deparse(src$name), deparse(sep), nas)
    },
    xlsx = , xls = sprintf("df <- as.data.frame(readxl::read_excel(%s, sheet = %s, na = %s))", deparse(src$name), deparse(src$sheet), nas),
    xpt = sprintf("df <- as.data.frame(haven::read_xpt(%s))", deparse(src$name)),
    sas7bdat = sprintf("df <- as.data.frame(haven::read_sas(%s))", deparse(src$name)),
    sprintf("df <- NULL # unknown file type: %s", src$name)
  )
}

#' Evaluate an expression in the context of a data frame
#' @param expr character with the expression
#' @param df data.frame in which the expression is evaluated
#' @return the result of the expression
#' @keywords internal
dm_eval <- function(expr, df){
  if(is.null(expr) || !nzchar(trimws(expr))) stop("expression is empty", call. = FALSE)
  eval(parse(text = expr), envir = df, enclos = globalenv())
}

#' Apply a single transformation step
#' @param df data.frame
#' @param s list describing the step (see top of this file)
#' @return the transformed data.frame
#' @keywords internal
dm_apply_step <- function(df, s){
  chk <- function(cols) {
    miss <- setdiff(cols, names(df))
    if(length(miss) > 0) stop("column(s) not found: ", paste(miss, collapse = ", "), call. = FALSE)
  }
  switch(s$type,
    numeric = {
      chk(s$cols)
      for(cl in s$cols) df[[cl]] <- suppressWarnings(as.numeric(as.character(df[[cl]])))
      df
    },
    na = {
      chk(s$cols)
      vals <- trimws(strsplit(s$values, ",", fixed = TRUE)[[1]])
      for(cl in s$cols){
        v <- as.character(df[[cl]])
        v[trimws(v) %in% vals] <- NA
        df[[cl]] <- utils::type.convert(v, as.is = TRUE)
      }
      df
    },
    filter = {
      keep <- as.logical(dm_eval(s$expr, df)) %in% TRUE
      if(length(keep) == 1) keep <- rep(keep, nrow(df))
      df[keep, , drop = FALSE]
    },
    derive = {
      if(!nzchar(s$name)) stop("new column needs a name", call. = FALSE)
      res <- dm_eval(s$expr, df)
      if(is.null(res)) stop("expression returned NULL", call. = FALSE)
      df[[s$name]] <- res
      df
    },
    rename = {
      chk(s$from)
      if(!nzchar(s$to)) stop("new name is empty", call. = FALSE)
      if(s$to %in% setdiff(names(df), s$from)) stop("column '", s$to, "' already exists", call. = FALSE)
      names(df)[names(df) == s$from] <- s$to
      df
    },
    drop = {
      chk(s$cols)
      df[, setdiff(names(df), s$cols), drop = FALSE]
    },
    sort = {
      chk(s$cols)
      df[do.call(order, unname(as.list(df[s$cols]))), , drop = FALSE]
    },
    edit = {
      chk(s$col)
      if(s$row < 1 || s$row > nrow(df)) stop("row ", s$row, " does not exist", call. = FALSE)
      v <- s$value
      if(is.numeric(df[[s$col]])){
        vn <- suppressWarnings(as.numeric(v))
        if(is.na(vn) && !(trimws(v) %in% c("", "NA"))) stop("'", v, "' is not a number", call. = FALSE)
        v <- vn
      }else if(is.factor(df[[s$col]])){
        df[[s$col]] <- as.character(df[[s$col]])
      }
      df[[s$col]][s$row] <- v
      df
    },
    stop("unknown step type: ", s$type, call. = FALSE)
  )
}

#' Apply all transformation steps in order
#'
#' @param df data.frame with the raw data
#' @param steps list of steps
#' @return a list with `data` (result so far), `error` (NULL or message) and `failed` (index of the failing step or 0)
#' @keywords internal
dm_apply_steps <- function(df, steps){
  for(i in seq_along(steps)){
    res <- tryCatch(dm_apply_step(df, steps[[i]]), error = function(e) e)
    if(inherits(res, "error")) return(list(data = df, error = paste0("Step ", i, ": ", conditionMessage(res)), failed = i))
    df <- res
  }
  list(data = df, error = NULL, failed = 0)
}

#' R code for a single step (acts on an object called df)
#' @param s list describing the step
#' @return character vector with R code
#' @keywords internal
dm_step_code <- function(s){
  q <- function(x) deparse(x, width.cutoff = 500)
  switch(s$type,
    numeric = sprintf("df[[%s]] <- suppressWarnings(as.numeric(as.character(df[[%s]])))", vapply(s$cols, q, ""), vapply(s$cols, q, "")),
    na = {
      vals <- q(trimws(strsplit(s$values, ",", fixed = TRUE)[[1]]))
      unlist(lapply(s$cols, function(cl) c(
        sprintf("v <- as.character(df[[%s]]); v[trimws(v) %%in%% %s] <- NA", q(cl), vals),
        sprintf("df[[%s]] <- utils::type.convert(v, as.is = TRUE)", q(cl)))))
    },
    filter = sprintf("df <- df[as.logical(with(df, %s)) %%in%% TRUE, , drop = FALSE]", s$expr),
    derive = sprintf("df[[%s]] <- with(df, %s)", q(s$name), s$expr),
    rename = sprintf("names(df)[names(df) == %s] <- %s", q(s$from), q(s$to)),
    drop   = sprintf("df <- df[, setdiff(names(df), %s), drop = FALSE]", q(s$cols)),
    sort   = sprintf("df <- df[order(%s), , drop = FALSE]", paste0("df[[", vapply(s$cols, q, ""), "]]", collapse = ", ")),
    edit   = sprintf("df[[%s]][%d] <- %s", q(s$col), as.integer(s$row), if(grepl("^-?[0-9.eE+-]+$", trimws(s$value))) trimws(s$value) else q(s$value)),
    sprintf("# unknown step: %s", s$type)
  )
}

#' Short human readable description of a step
#' @param s list describing the step
#' @return a single character
#' @keywords internal
dm_step_label <- function(s){
  switch(s$type,
    numeric = paste("Convert to numeric:", paste(s$cols, collapse = ", ")),
    na      = paste0("Set to missing (", s$values, "): ", paste(s$cols, collapse = ", ")),
    filter  = paste("Keep rows where:", s$expr),
    derive  = paste0("New column ", s$name, " = ", s$expr),
    rename  = paste0("Rename ", s$from, " -> ", s$to),
    drop    = paste("Drop:", paste(s$cols, collapse = ", ")),
    sort    = paste("Sort by:", paste(s$cols, collapse = ", ")),
    edit    = paste0("Edit cell: row ", s$row, ", ", s$col, " = ", s$value),
    s$type
  )
}

#' Guess which source column belongs to which standard column
#' @param cols character vector with the column names of the data
#' @return named character vector (names are standard columns, values are source columns or "")
#' @keywords internal
dm_guess_map <- function(cols){
  low <- tolower(cols)
  out <- vapply(names(dm_aliases), function(std){
    hit <- match(dm_aliases[[std]], low)
    hit <- hit[!is.na(hit)]
    if(length(hit) > 0) cols[hit[1]] else ""
  }, character(1))
  out
}

#' Rename columns to the standard names
#'
#' A column that already has a standard name, but is not the mapped one, is renamed to `<name>_orig`.
#' @param df data.frame
#' @param map named character vector (standard name = source column), empty strings are skipped
#' @return data.frame with renamed columns
#' @keywords internal
dm_map_columns <- function(df, map){
  nm  <- names(df)
  new <- nm
  for(std in names(map)){
    src <- map[[std]]
    if(is.null(src) || is.na(src) || !nzchar(src) || !src %in% nm) next
    idx <- match(src, nm)
    clash <- which(nm == std & seq_along(nm) != idx)
    if(length(clash) > 0) new[clash] <- paste0(std, "_orig")
    new[idx] <- std
  }
  names(df) <- make.unique(new, sep = "_")
  df
}

#' Basic checks on a dataset that will be used in nlmixr2
#'
#' @param df data.frame after column mapping
#' @return data.frame with columns Check, Status (ok/warning/error) and Detail
#' @keywords internal
dm_check <- function(df){
  out <- list()
  add <- function(check, status, detail = "") out[[length(out) + 1]] <<- data.frame(Check = check, Status = status, Detail = detail, stringsAsFactors = FALSE)
  req <- c("ID", "TIME", "DV")
  miss <- setdiff(req, names(df))
  if(length(miss) > 0) add("Required columns", "error", paste("missing:", paste(miss, collapse = ", "))) else add("Required columns", "ok", "ID, TIME and DV present")
  if(nrow(df) == 0){
    add("Rows", "error", "no rows left")
    return(do.call(rbind, out))
  }
  for(cl in intersect(req, names(df))){
    if(!is.numeric(df[[cl]])) add(paste(cl, "numeric"), "error", "column is not numeric, convert it in the Transform tab")
  }
  if("ID" %in% names(df)){
    add("Subjects", "ok", paste(length(unique(df$ID)), "subjects,", nrow(df), "rows"))
    if(anyNA(df$ID)) add("ID missing", "error", paste(sum(is.na(df$ID)), "rows without ID"))
  }
  if("TIME" %in% names(df)){
    if(anyNA(df$TIME)) add("TIME missing", "error", paste(sum(is.na(df$TIME)), "rows without TIME"))
    if("ID" %in% names(df) && is.numeric(df$TIME)){
      bad <- tapply(df$TIME, df$ID, function(x) any(diff(x[!is.na(x)]) < 0))
      if(any(bad, na.rm = TRUE)) add("Time order", "error", paste("TIME decreases within ID for", sum(bad, na.rm = TRUE), "subject(s), sort by ID and TIME"))
      else add("Time order", "ok", "TIME is non-decreasing within each ID")
    }
  }
  if(all(c("DV") %in% names(df))){
    isobs <- if("EVID" %in% names(df)) df$EVID %in% 0 else if("AMT" %in% names(df)) (is.na(df$AMT) | df$AMT %in% 0) else rep(TRUE, nrow(df))
    nmiss <- sum(isobs & is.na(df$DV))
    if(nmiss > 0) add("DV on observation rows", "warning", paste(nmiss, "observation rows have a missing DV (drop them or set EVID/MDV)"))
    else add("DV on observation rows", "ok", "no missing DV on observation rows")
  }
  if(!"EVID" %in% names(df) && !"AMT" %in% names(df)) add("Dosing records", "warning", "no AMT or EVID column, only observations present")
  if(all(c("ID", "TIME") %in% names(df))){
    keys <- df[intersect(c("ID", "TIME", "EVID"), names(df))]
    nd   <- sum(duplicated(keys))
    if(nd > 0) add("Duplicate records", "warning", paste(nd, "rows repeat the same ID/TIME/EVID"))
  }
  chars <- names(df)[vapply(df, function(x) is.character(x) || is.factor(x), logical(1))]
  if(length(chars) > 0) add("Text columns", "warning", paste("not numeric:", paste(chars, collapse = ", "), "(fine unless used as covariates)"))
  do.call(rbind, out)
}

#' Create a script that reproduces the dataset from the source file
#'
#' @param steps list of steps
#' @param src list with `name`, `sheet`, `na`, `sep` describing the source file
#' @param map named character vector with the column mapping
#' @param outname name of the dataset that is saved
#' @return character vector with the lines of the script
#' @keywords internal
dm_script <- function(steps, src, map, outname = "dataset"){
  map <- map[!is.na(map) & nzchar(map) & map != names(map)]
  c(sprintf("# Created by shinyMixR Data tab on %s", format(Sys.time(), "%Y-%m-%d %H:%M")),
    sprintf("# Source file: %s", src$name),
    "",
    dm_read_code(src),
    "",
    if(length(steps) > 0) unlist(lapply(seq_along(steps), function(i) c(sprintf("# Step %d: %s", i, dm_step_label(steps[[i]])), dm_step_code(steps[[i]])))),
    if(length(map) > 0) c("", "# Column mapping (an existing column with a standard name is kept as <name>_orig)",
      unlist(lapply(seq_along(map), function(i){
        std <- names(map)[i]; src <- unname(map[i])
        c(sprintf("if (%s %%in%% names(df)) names(df)[names(df) == %s] <- %s", deparse(std), deparse(std), deparse(paste0(std, "_orig"))),
          sprintf("names(df)[names(df) == %s] <- %s", deparse(src), deparse(std)))
      }))),
    "",
    sprintf("saveRDS(df, %s)", deparse(paste0(outname, ".rds"))))
}

#' Make a valid dataset name from a file name
#'
#' The dataset name is used in the model file (`data = "name"`), so it has to be a valid R name.
#' @param x character with a file name without extension
#' @return a single character
#' @keywords internal
dm_safe_name <- function(x){
  x <- gsub("[^A-Za-z0-9_.]", "_", x)
  if(!grepl("^[A-Za-z]", x)) x <- paste0("d_", x)
  x
}
