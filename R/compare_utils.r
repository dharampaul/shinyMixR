#------------------------------------------ compare_utils ------------------------------------------
# Helpers for the model comparison tab. Pure R (no shiny).

#' Key used to match parameter names between models (ignores a leading t/l on common PK names)
#' @param x character vector with parameter names
#' @return character vector with keys
#' @keywords internal
cmp_key <- function(x) sub("^[tl](cl|v|vc|vp|vp2|v1|v2|v3|q|q1|q2|ka|f|lag|tlag|kel|k12|k21)$", "\\1", tolower(x))

#' Number of estimated parameters, AIC and BIC from a fit
#' @param path path to the .res.rds file of a model
#' @return list with npar, aic and bic (NA when not available)
#' @keywords internal
cmp_fit_extra <- function(path){
  out <- list(npar = NA_real_, aic = NA_real_, bic = NA_real_)
  if(!file.exists(path)) return(out)
  fit <- try(readRDS(path), silent = TRUE)
  if(inherits(fit, "try-error")) return(out)
  one <- function(x) if(length(x) > 0) suppressWarnings(as.numeric(x[1])) else NA_real_
  ini <- try(fit$iniDf, silent = TRUE)
  if(is.data.frame(ini) && "fix" %in% names(ini)) out$npar <- sum(!ini$fix)
  od <- try(fit$objDf, silent = TRUE)
  if(is.data.frame(od)){
    if("AIC" %in% names(od)) out$aic <- one(od$AIC)
    if("BIC" %in% names(od)) out$bic <- one(od$BIC)
  }
  out
}

#' Fit summary of several models
#'
#' @param proj project object (see \code{\link{get_proj}})
#' @param models character vector with model names
#' @param ref name of the reference model
#' @param projloc location of the project (used to read the full fit for AIC/BIC)
#' @return data.frame with one row per model
#' @keywords internal
cmp_summary <- function(proj, models, ref = models[1], projloc = "."){
  models <- models[models %in% names(proj)]
  rows <- lapply(models, function(m){
    res  <- proj[[m]]$results
    meta <- try(proj[[m]]$modeleval$meta, silent = TRUE)
    if(inherits(meta, "try-error") || is.null(meta)) meta <- list()
    ex   <- cmp_fit_extra(file.path(projloc, "shinyMixR", paste0(m, ".res.rds")))
    ofv  <- if(is.null(res)) NA_real_ else suppressWarnings(as.numeric(res$OBJF))
    if(is.na(ex$aic) && !is.na(ofv) && !is.na(ex$npar)) ex$aic <- ofv + 2 * ex$npar
    data.frame(Model = m, Method = meta$est %||% "", Data = meta$data %||% "", OFV = ofv, npar = ex$npar, AIC = ex$aic, BIC = ex$bic,
               CondNr = if(is.null(res$CONDNR)) NA_real_ else suppressWarnings(as.numeric(res$CONDNR)),
               Runtime = if(is.null(res$tottime)) NA_real_ else suppressWarnings(as.numeric(res$tottime)),
               stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, rows)
  if(is.null(d)) return(data.frame())
  i <- match(ref, d$Model)
  if(is.na(i)) i <- 1
  d$dOFV <- d$OFV - d$OFV[i]
  d$dAIC <- d$AIC - d$AIC[i]
  d$dBIC <- d$BIC - d$BIC[i]
  # likelihood ratio test of the reference (reduced) against each model with more parameters
  chi <- d$OFV[i] - d$OFV
  df  <- d$npar - d$npar[i]
  ok  <- !is.na(chi) & !is.na(df) & df > 0
  d$LRT_df <- ifelse(ok, df, NA)
  pv       <- stats::pchisq(ifelse(ok & chi > 0, chi, 0), ifelse(ok, df, 1), lower.tail = FALSE)
  d$LRT_p  <- ifelse(ok, pv, NA)
  d$Comparable <- ifelse(d$Method == d$Method[i] & d$Data == d$Data[i], "yes", "check method/data")
  d$Comparable[i] <- "reference"
  d[, c("Model", "Method", "Data", "OFV", "dOFV", "npar", "AIC", "dAIC", "BIC", "dBIC", "LRT_df", "LRT_p", "CondNr", "Runtime", "Comparable")]
}

#' Parameter estimates of several models side by side (numeric)
#'
#' @param proj project object
#' @param models character vector with model names
#' @param ref name of the reference model (used for the percentage difference)
#' @param backt logical, use back-transformed estimates
#' @param bsv logical, add the BSV (CV%) column for each model
#' @param keymatch logical, match names ignoring a leading t/l (tcl and lcl are the same parameter)
#' @param diff logical, add the percentage difference with the reference
#' @return data.frame with Parameter and, per model, the estimate and %RSE (and BSV, difference)
#' @keywords internal
cmp_params <- function(proj, models, ref = models[1], backt = FALSE, bsv = FALSE, keymatch = TRUE, diff = TRUE){
  models <- models[models %in% names(proj)]
  models <- models[vapply(models, function(m) is.data.frame(proj[[m]]$results$partbl), logical(1))]
  if(length(models) == 0) return(data.frame(Result = "no results"))
  get1 <- function(m){
    tb  <- proj[[m]]$results$partbl
    est <- if(backt && "Back-transformed" %in% names(tb)) tb$`Back-transformed` else tb$Estimate
    d <- data.frame(Parameter = row.names(tb), key = if(keymatch) cmp_key(row.names(tb)) else row.names(tb), stringsAsFactors = FALSE)
    d$est <- suppressWarnings(as.numeric(est))
    d$rse <- if("%RSE" %in% names(tb)) suppressWarnings(as.numeric(tb$`%RSE`)) else NA_real_
    d$bsv <- if("BSV(CV%)" %in% names(tb)) suppressWarnings(as.numeric(tb$`BSV(CV%)`)) else NA_real_
    d[!duplicated(d$key), ]
  }
  lst  <- stats::setNames(lapply(models, get1), models)
  keys <- unique(unlist(lapply(lst, `[[`, "key")))
  nm1  <- unname(vapply(keys, function(k) {for(m in lst){i <- match(k, m$key); if(!is.na(i)) return(m$Parameter[i])}; k}, character(1)))
  out  <- data.frame(Parameter = nm1, stringsAsFactors = FALSE)
  refm <- if(ref %in% models) ref else models[1]
  for(m in models){
    d <- lst[[m]][match(keys, lst[[m]]$key), ]
    out[[m]]                <- d$est
    out[[paste0(m, " %RSE")]] <- d$rse
    if(bsv)  out[[paste0(m, " BSV%")]] <- d$bsv
    if(diff && m != refm){
      er <- lst[[refm]]$est[match(keys, lst[[refm]]$key)]
      out[[paste0(m, " diff% vs ", refm)]] <- ifelse(is.na(er) | er == 0, NA, 100 * (d$est - er) / abs(er))
    }
  }
  out
}
