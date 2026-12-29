#------------------------------------------ spaghetti plot helpers ------------------------------------------
#' Prepare a dataset for a spaghetti plot
#'
#' Selects the observation records, converts time and the dependent variable to numeric,
#' removes records with missing values and optionally applies a subset expression.
#'
#' @param df data.frame
#' @param id,time,dv names of the subject, time and concentration (dependent variable) columns
#' @param obs_only logical, keep only observation records (EVID == 0 or, without EVID, MDV == 0)
#' @param subset character with an R expression evaluated within the data (empty for no subset)
#' @param log_y logical, records with a non-positive value are removed (they cannot be shown on a log scale)
#' @return data.frame, with attribute `dropped_log` (number of records removed because of the log scale)
#' @keywords internal
spag_prep <- function(df, id, time, dv, obs_only = TRUE, subset = "", log_y = FALSE){
  df  <- as.data.frame(df, stringsAsFactors = FALSE)
  mis <- setdiff(c(id, time, dv), names(df))
  if(length(mis) > 0) stop("Column(s) not found in the data: ", paste(mis, collapse = ", "), call. = FALSE)
  if(isTRUE(obs_only)){
    if("EVID" %in% names(df))     df <- df[which(as.numeric(as.character(df$EVID)) == 0), , drop = FALSE]
    else if("MDV" %in% names(df)) df <- df[which(as.numeric(as.character(df$MDV)) == 0), , drop = FALSE]
  }
  if(!is.null(subset) && nzchar(trimws(subset))){
    keep <- tryCatch(eval(parse(text = subset), envir = df, enclos = baseenv()),
                     error = function(e) stop("Subset expression failed: ", conditionMessage(e), call. = FALSE))
    if(!is.logical(keep) || length(keep) != nrow(df)) stop("The subset expression must give TRUE/FALSE for every row", call. = FALSE)
    df <- df[which(keep), , drop = FALSE]
  }
  df[[time]] <- suppressWarnings(as.numeric(as.character(df[[time]])))
  df[[dv]]   <- suppressWarnings(as.numeric(as.character(df[[dv]])))
  df <- df[!is.na(df[[time]]) & !is.na(df[[dv]]) & !is.na(df[[id]]), , drop = FALSE]
  ndrop <- 0
  if(isTRUE(log_y)){
    ndrop <- sum(df[[dv]] <= 0)
    df    <- df[df[[dv]] > 0, , drop = FALSE]
  }
  if(nrow(df) == 0) stop("No records left to plot (check the columns, EVID/MDV and subset)", call. = FALSE)
  # subjects in numeric order when possible, otherwise as they appear
  lev <- unique(df[[id]])
  num <- suppressWarnings(as.numeric(as.character(lev)))
  if(!anyNA(num)) lev <- lev[order(num)]
  df[[id]] <- factor(df[[id]], levels = lev)
  df <- df[order(df[[id]], df[[time]]), , drop = FALSE]
  attr(df, "dropped_log") <- ndrop
  df
}

#' Spaghetti plot of concentration versus time
#'
#' @param df data.frame, preferably prepared with `spag_prep`
#' @param id,time,dv names of the subject, time and concentration columns
#' @param colour name of a column to colour by (empty or "[none]" for one colour)
#' @param layout "all" gives one graph with all subjects, "each" gives a separate panel per subject and
#'   "group" gives a panel per level of the `panel` column (e.g. arm) with the subjects of that level
#' @param panel name of the column that defines the panels in case of `layout = "group"`
#' @param ncol number of panel columns in case of `layout = "each"` or `"group"` (NA for automatic)
#' @param scales scales of the panels ("fixed", "free", "free_x" or "free_y")
#' @param points,lines logical, show points and/or lines
#' @param alpha,size transparency and size of the lines (points are slightly larger)
#' @param log_y logical, log10 scale for the y-axis
#' @param title,xlab,ylab plot title and axis labels (empty for defaults)
#' @param legend logical, show the legend when colouring
#' @return a ggplot object
#' @keywords internal
spag_plot <- function(df, id, time, dv, colour = "", layout = c("all", "each", "group"), panel = "", ncol = NA, scales = "fixed",
                      points = TRUE, lines = TRUE, alpha = 0.7, size = 0.7, log_y = FALSE,
                      title = "", xlab = "", ylab = "", legend = TRUE){
  layout <- match.arg(layout)
  if(!points && !lines) stop("Show at least points or lines", call. = FALSE)
  if(layout == "group" && (is.null(panel) || !nzchar(panel) || !panel %in% names(df)))
    stop("Select the column that defines the panels (e.g. ARM)", call. = FALSE)
  usecol <- !is.null(colour) && nzchar(colour) && !colour %in% c("[none]", "[empty]") && colour %in% names(df)
  # several subjects in one panel: without a colour choice the subjects get their own colour
  if(layout == "group" && !usecol){colour <- id; usecol <- TRUE}
  if(usecol) df[[colour]] <- factor(df[[colour]])
  df[[id]] <- factor(df[[id]])
  if(layout == "group"){
    lev <- unique(df[[panel]]); num <- suppressWarnings(as.numeric(as.character(lev)))
    if(!anyNA(num)) lev <- lev[order(num)]
    df[[panel]]   <- factor(df[[panel]], levels = lev)
    df$.spagroup  <- interaction(df[[id]], df[[panel]], drop = TRUE)   # a subject is a line, also when IDs repeat between panels
  }else{
    df$.spagroup  <- df[[id]]
  }

  if(usecol){
    p <- ggplot(df, aes(x = .data[[time]], y = .data[[dv]], group = .data$.spagroup, colour = .data[[colour]]))
  }else{
    p <- ggplot(df, aes(x = .data[[time]], y = .data[[dv]], group = .data$.spagroup))
  }
  fixcol <- "steelblue4"
  if(lines){
    p <- if(usecol) p + geom_line(alpha = alpha, linewidth = size) else p + geom_line(alpha = alpha, linewidth = size, colour = fixcol)
  }
  if(points){
    p <- if(usecol) p + geom_point(alpha = alpha, size = size * 2) else p + geom_point(alpha = alpha, size = size * 2, colour = fixcol)
  }
  if(layout %in% c("each", "group")){
    fvar <- if(layout == "each") id else panel
    npan <- nlevels(factor(df[[fvar]]))
    if(is.null(ncol) || is.na(ncol)) ncol <- min(4, npan)
    p <- p + facet_wrap(vars(.data[[fvar]]), ncol = ncol, scales = scales, labeller = label_both)
  }
  if(log_y) p <- p + scale_y_log10()
  p <- p + labs(title = if(nzchar(title)) title else NULL,
                x = if(nzchar(xlab)) xlab else time,
                y = if(nzchar(ylab)) ylab else dv,
                colour = if(usecol) colour else NULL) +
    theme_shinyMixR()
  if(!legend || !usecol) p <- p + theme(legend.position = "none")
  p
}

#' Height (pixels) of a spaghetti plot
#'
#' One graph has a fixed height, separate panels get a height per row of panels.
#' @param layout "all", "each" or "group"
#' @param npanel number of panels (subjects for "each", levels of the panel column for "group")
#' @param ncol number of panel columns (NA for automatic, as in `spag_plot`)
#' @param height height for one graph
#' @param panel_height height of one row of panels
#' @return numeric height in pixels
#' @keywords internal
spag_height <- function(layout, npanel, ncol = NA, height = 500, panel_height = 220){
  if(layout == "all") return(height)
  if(is.null(ncol) || is.na(ncol)) ncol <- min(4, max(npanel, 1))
  max(height, ceiling(max(npanel, 1) / ncol) * panel_height + 60)
}
