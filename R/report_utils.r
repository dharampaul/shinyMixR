#------------------------------------------ report helpers (ggPMX) ------------------------------------------
#' Make a safe file name for a report
#' @param x character
#' @return character with only letters, numbers, underscore, dash and dot
#' @keywords internal
rp_safe_name <- function(x){
  x <- gsub("[^A-Za-z0-9_.-]+", "_", trimws(x))
  if(!nzchar(x)) "report" else x
}

#' Models of a project that have a saved fit (a .res.rds file)
#' @param projloc project folder
#' @return character vector with model names
#' @keywords internal
rp_models <- function(projloc){
  sort(sub("\\.res\\.rds$", "", list.files(file.path(projloc, "shinyMixR"), pattern = "\\.res\\.rds$")))
}

#' Convert the pages input of the individual template to what ggPMX expects
#' @param x character: "all", a range like "1:3" or a comma separated list like "1,2,5"
#' @return "all" or an integer vector
#' @keywords internal
rp_pages <- function(x){
  x <- gsub("\\s", "", as.character(x)[1])
  if(is.na(x) || !nzchar(x) || tolower(x) == "all") return("all")
  if(grepl("^[0-9]+:[0-9]+$", x)){ p <- as.integer(strsplit(x, ":")[[1]]); return(seq(p[1], p[2])) }
  if(grepl("^[0-9]+(,[0-9]+)*$", x)) return(as.integer(strsplit(x, ",")[[1]]))
  stop("Pages must be 'all', a range like 1:3 or a list like 1,2,5", call. = FALSE)
}

#' Create a ggPMX report for a fitted model
#'
#' Reads the saved nlmixr2 fit of a model, creates a ggPMX controller with \code{ggPMX::pmx_nlmixr} and renders the
#' report with \code{ggPMX::pmx_report}.
#'
#' @param projloc project folder
#' @param mod model name (a file `shinyMixR/<mod>.res.rds` has to exist)
#' @param name name of the report (file name without extension)
#' @param format "word", "html", "pdf" or "all"
#' @param template ggPMX template ("standing", "individual") or the path to a custom Rmd template
#' @param title report title
#' @param vpc logical, let ggPMX simulate a VPC (can take long)
#' @param ctr_args named list with optional extra arguments for \code{ggPMX::pmx_nlmixr}: `dvid`, `conts`, `cats`, `strats` (character columns)
#' @param which_pages pages of the individual template: "all" or an integer vector (ignored for other templates)
#' @return character vector with the paths of the report files that were created
#' @keywords internal
rp_report <- function(projloc, mod, name = mod, format = "word", template = "standing", title = NULL, vpc = FALSE, which_pages = "all", ctr_args = list()){
  if(!requireNamespace("ggPMX", quietly = TRUE))
    stop("Package 'ggPMX' is not installed: install.packages('ggPMX')", call. = FALSE)
  fp <- file.path(projloc, "shinyMixR", paste0(mod, ".res.rds"))
  if(!file.exists(fp)) stop("No saved results found for ", mod, " (run the model with 'save results' on)", call. = FALSE)
  fit <- readRDS(fp)
  name <- rp_safe_name(name)
  dir  <- file.path(projloc, "reports", mod)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  ctr_args <- ctr_args[names(ctr_args) %in% c("dvid", "conts", "cats", "strats")]
  ctr_args <- ctr_args[vapply(ctr_args, function(x) length(x) > 0 && any(nzchar(x)), logical(1))]
  ctr <- do.call(ggPMX::pmx_nlmixr, c(list(fit = fit, vpc = vpc), ctr_args))
  args <- list(contr = ctr, name = name, save_dir = dir, output = "report", template = template, format = format)
  if(!is.null(title) && nzchar(title)) args$title <- title
  if(identical(template, "individual")) args$which_pages <- which_pages
  t0  <- Sys.time() - 2
  err <- tryCatch({do.call(ggPMX::pmx_report, args); NULL}, error = function(e) conditionMessage(e))
  fl <- list.files(dir, pattern = paste0("^", gsub("([.])", "\\\\\\1", name), "\\.(docx|pdf|html)$"), full.names = TRUE)
  # Keep only files written during this run (a failing LaTeX run can still leave a PDF behind)
  fl <- fl[file.info(fl)$mtime >= t0]
  if(!length(fl)) stop(if(!is.null(err)) err else "The report was not created; check the ggPMX messages in the R console", call. = FALSE)
  if(!is.null(err)) attr(fl, "warning") <- err
  fl
}

#' Split a comma separated text into a character vector
#' @param x character
#' @return character vector (empty when nothing was entered)
#' @keywords internal
rp_split <- function(x){
  x <- trimws(strsplit(as.character(x)[1], ",")[[1]])
  x[nzchar(x)]
}
