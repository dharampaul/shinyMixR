#------------------------------------------ autoinit helpers ------------------------------------------
#' Map the output of nlmixr2autoinit::getPPKinits to the parameter names of the model builder
#'
#' @param tab data frame with columns Parameters and Values (the `Recommended_initial_estimates` element)
#' @param ncmt number of compartments (1-3)
#' @return named list (cl, v, ka, q, vp, q2, vp2) with the values that are available (finite and > 0)
#' @keywords internal
ai_map <- function(tab, ncmt = 1){
  ncmt <- as.integer(ncmt)
  val  <- function(nm) { x <- suppressWarnings(as.numeric(tab$Values[trimws(tab$Parameters) == nm])); if(length(x)) x[1] else NA_real_ }
  out <- switch(as.character(ncmt),
    "1" = list(cl = val("CL"), v = val("Vd"), ka = val("Ka")),
    "2" = list(cl = val("CL"), v = val("Vc(2CMPT)"), ka = val("Ka"), q = val("Q(2CMPT)"), vp = val("Vp(2CMPT)")),
    "3" = list(cl = val("CL"), v = val("Vc(3CMPT)"), ka = val("Ka"), q = val("Q(3CMPT)"), vp = val("Vp(3CMPT)"),
               q2 = val("Q2(3CMPT)"), vp2 = val("Vp2(3CMPT)")),
    list())
  out[vapply(out, function(x) length(x) == 1 && is.finite(x) && x > 0, logical(1))]
}

#' Estimate initial values from a dataset with nlmixr2autoinit
#'
#' @param dat data frame in nlmixr2 format (ID, TIME, DV, EVID, AMT, ...)
#' @param ncores number of cores
#' @return the `Recommended_initial_estimates` data frame (Parameters, Methods, Values)
#' @keywords internal
ai_run <- function(dat, ncores = 2){
  if(!requireNamespace("nlmixr2autoinit", quietly = TRUE))
    stop("Package 'nlmixr2autoinit' is not installed: install.packages('nlmixr2autoinit')", call. = FALSE)
  names(dat) <- toupper(names(dat))
  res <- nlmixr2autoinit::getPPKinits(dat = dat, ncores = ncores, verbose = FALSE)
  res$Recommended_initial_estimates
}
