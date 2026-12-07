#------------------------------------------ model_builder ------------------------------------------
# Code generation for the "New model" dialog: builds a shinyMixR model file from a few choices.
# Pure R (no shiny) so it can be tested without the app.

#' Default values of the structure options for the model builder
#' @return a list with the available choices
#' @keywords internal
mb_choices <- function(){
  list(ncmt = c("1 compartment" = 1, "2 compartments" = 2, "3 compartments" = 3),
       abs  = c("Oral, first order absorption" = "fo", "IV bolus" = "iv"),
       solver = c("linCmt() closed form" = "lin", "ODE" = "ode"),
       err  = c("Additive" = "add", "Proportional" = "prop", "Combined (add + prop)" = "comb", "Log-normal" = "lnorm"),
       est  = c("saem", "focei", "foce", "nlme"))
}

#' Names of the parameters that are available for between subject variability
#' @param ncmt number of compartments
#' @param abs absorption type ("fo" or "iv")
#' @return character vector with parameter names (cl, v, ka, q, vp, q2, vp2)
#' @keywords internal
mb_params <- function(ncmt = 1, abs = "fo"){
  ncmt <- as.integer(ncmt)
  c("cl", "v", if(abs == "fo") "ka", if(ncmt >= 2) c("q", "vp"), if(ncmt >= 3) c("q2", "vp2"))
}

#' Generate the code of a model file
#'
#' @param spec list with: `name` (function name, equals the file name without extension), `data`, `desc`, `ref`, `imp`,
#'   `est`, `ncmt` (1-3), `abs` ("fo" or "iv"), `solver` ("lin" or "ode"), `err` ("add","prop","comb","lnorm"),
#'   `bsv` (character vector of parameters with between subject variability) and `init` (named list with typical values
#'   on the natural scale, for the parameters in \code{mb_params}).
#' @return character vector with the lines of the model file
#' @keywords internal
mb_code <- function(spec){
  ncmt <- as.integer(spec$ncmt %||% 1)
  abs  <- spec$abs %||% "fo"
  solv <- spec$solver %||% "lin"
  err  <- spec$err %||% "add"
  pars <- mb_params(ncmt, abs)
  defi <- list(cl = 1, v = 10, ka = 1, q = 1, vp = 10, q2 = 0.5, vp2 = 20)
  init <- utils::modifyList(defi, spec$init %||% list())
  bsv  <- intersect(if(is.null(spec$bsv)) c("cl", "v", if(abs == "fo") "ka") else spec$bsv, pars)
  q    <- function(x) paste0("\"", gsub("\"", "\\\\\"", x), "\"")

  # initial estimates and parameter definitions
  ini <- unlist(lapply(pars, function(p) sprintf("    t%s <- log(%s)", p, format(init[[p]], scientific = FALSE))))
  ini <- c(ini, unlist(lapply(bsv, function(p) sprintf("    eta.%s ~ 0.3", p))))
  ini <- c(ini, switch(err,
    add = "    add.err <- 0.1", prop = "    prop.err <- 0.1", comb = c("    add.err <- 0.1", "    prop.err <- 0.1"),
    lnorm = "    lnorm.sd <- 0.2"))
  defs <- vapply(pars, function(p) sprintf("    %s <- exp(t%s%s)", p, p, if(p %in% bsv) paste0(" + eta.", p) else ""), character(1))
  errt <- switch(err, add = "add(add.err)", prop = "prop(prop.err)", comb = "add(add.err) + prop(prop.err)", lnorm = "lnorm(lnorm.sd)")

  if(solv == "lin"){
    body <- c(defs, sprintf("    linCmt() ~ %s", errt))
  }else{
    cen  <- "central"
    dd   <- c(if(abs == "fo") "    d/dt(depot) = -ka * depot",
              sprintf("    d/dt(central) = %s- cl / v * central%s%s", if(abs == "fo") "ka * depot " else "",
                      if(ncmt >= 2) " - q / v * central + q / vp * periph1" else "",
                      if(ncmt >= 3) " - q2 / v * central + q2 / vp2 * periph2" else ""))
    if(ncmt >= 2) dd <- c(dd, "    d/dt(periph1) = q / v * central - q / vp * periph1")
    if(ncmt >= 3) dd <- c(dd, "    d/dt(periph2) = q2 / v * central - q2 / vp2 * periph2")
    body <- c(defs, dd, "    cp = central / v", sprintf("    cp ~ %s", errt))
  }
  c(sprintf("%s <- function() {", spec$name),
    sprintf("  data = %s", q(spec$data %||% "")),
    sprintf("  desc = %s", q(spec$desc %||% "")),
    sprintf("  ref  = %s", q(spec$ref %||% "")),
    sprintf("  imp  = %s", spec$imp %||% 1),
    sprintf("  est  = %s", q(spec$est %||% "saem")),
    "  ini({", ini, "  })",
    "  model({", body, "  })",
    "}")
}

# fallback for NULL values (also in R < 4.4)
`%||%` <- function(x, y) if(is.null(x) || length(x) == 0) y else x
