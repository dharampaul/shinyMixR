#------------------------------------------ module_spaghetti_ui ------------------------------------------
#' Spaghetti plot module for UI
#'
#' @description Shiny module that shows the concentration-time profiles of a project dataset,
#' either as one graph with all subjects or as a separate graph for each subject.
#'
#' @param id Module id
#'
#' @export
#' @return A list of html tags used for th UI of the app
module_spaghetti_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      tabBox(width = 4, title = "", id = ns("spagtabs"),
        tabPanel("Data",
          selectInput(ns("ds"), "Dataset in the data folder of the project", choices = ""),
          actionButton(ns("refresh"), "Refresh list", icon = icon("rotate")),
          br(), br(),
          fluidRow(
            column(4, selectInput(ns("idcol"),   "Subject (ID):", choices = "")),
            column(4, selectInput(ns("timecol"), "Time:",         choices = "")),
            column(4, selectInput(ns("dvcol"),   "Concentration:", choices = ""))
          ),
          selectInput(ns("colour"), "Colour by (optional):", choices = "[none]"),
          checkboxInput(ns("obsonly"), "Observation records only (EVID = 0 / MDV = 0, when available)", value = TRUE),
          textInput(ns("subset"), "Subset (R expression, optional)", value = "", placeholder = "e.g. ARM == 'TA-2' & TIME <= 4")
        ),
        tabPanel("Plot",
          radioButtons(ns("layout"), "Layout",
                       c("One graph for all subjects" = "all",
                         "Separate graph for each subject" = "each",
                         "Several subjects per graph (panel by a column, e.g. ARM)" = "group")),
          conditionalPanel(sprintf("input['%s'] == 'group'", ns("layout")),
            selectInput(ns("panelcol"), "Panel by (one panel per value; subjects of that value are drawn together):", choices = ""),
            helpText("Without 'Colour by' the subjects in a panel get their own colour.")
          ),
          conditionalPanel(sprintf("['each','group'].indexOf(input['%s']) > -1", ns("layout")),
            fluidRow(
              column(6, numericInput(ns("ncol"), "Number of panel columns (empty = automatic):", NA, min = 1, step = 1)),
              column(6, selectInput(ns("scales"), "Scales of the panels:", c("fixed", "free", "free_x", "free_y")))
            ),
            numericInput(ns("panelh"), "Height of one row of panels (px):", 220, min = 100, step = 20)
          ),
          fluidRow(
            column(6, checkboxInput(ns("lines"),  "Lines",  value = TRUE)),
            column(6, checkboxInput(ns("points"), "Points", value = TRUE))
          ),
          fluidRow(
            column(6, sliderInput(ns("alpha"), "Transparency (alpha):", min = 0.1, max = 1, value = 0.7, step = 0.1)),
            column(6, sliderInput(ns("size"),  "Line size:", min = 0.2, max = 2, value = 0.7, step = 0.1))
          ),
          checkboxInput(ns("logy"), "Log scale for the y-axis (values <= 0 are left out)", value = FALSE),
          checkboxInput(ns("legend"), "Show legend (when colouring)", value = TRUE),
          textInput(ns("ptitle"), "Title", value = ""),
          textInput(ns("xlab"), "X label", value = ""),
          textInput(ns("ylab"), "Y label", value = ""),
          numericInput(ns("plheight"), "Height of a single graph (px):", 500, min = 200, step = 50)
        )
      ),
      box(width = 8, title = "Concentration-time profiles", status = "primary", solidHeader = FALSE,
        actionButton(ns("make"), "Create plot", icon = icon("play")),
        downloadButton(ns("dlpng"), "Download PNG"),
        br(), br(),
        textOutput(ns("info")),
        plotOutput(ns("plotout"), height = "auto")
      )
    )
  )
}

#------------------------------------------ module_spaghetti_server ------------------------------------------
#' Spaghetti plot module for server
#'
#' @param id Module id
#' @param r reactive values object that is defined top-level
#'
#' @export
#' @return No return value, called for side effects
module_spaghetti_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    datadir <- function() file.path(r$this_wd, "data")

    # List of datasets in the project (refresh when the tab is opened)
    refresh_ds <- function(){
      f <- list.files(datadir(), pattern = "\\.(rds|csv)$", ignore.case = TRUE)
      updateSelectInput(session, "ds", choices = f, selected = if(!is.null(input$ds) && input$ds %in% f) input$ds else NULL)
    }
    observeEvent(r$active_tab, {if(identical(r$active_tab, "spag")) refresh_ds()}, ignoreInit = TRUE)
    observeEvent(input$refresh, refresh_ds())

    # Read the selected dataset
    dat <- reactive({
      req(input$ds, nzchar(input$ds))
      path <- file.path(datadir(), input$ds)
      req(file.exists(path))
      res <- tryCatch(dm_read(path), error = function(e) e)
      if(inherits(res, "error")){
        myalert(paste("Could not read the data:", conditionMessage(res)), type = "error")
        return(NULL)
      }
      res
    })

    # Fill the column selections (guess standard names, keep earlier choices when possible)
    observeEvent(dat(), {
      d <- dat(); req(d)
      cols <- names(d)
      g <- dm_guess_map(cols)
      updateSelectInput(session, "idcol",   choices = cols, selected = if(nzchar(g["ID"]))   g["ID"]   else cols[1])
      updateSelectInput(session, "timecol", choices = cols, selected = if(nzchar(g["TIME"])) g["TIME"] else cols[min(2, length(cols))])
      updateSelectInput(session, "dvcol",   choices = cols, selected = if(nzchar(g["DV"]))   g["DV"]   else cols[min(3, length(cols))])
      updateSelectInput(session, "colour",  choices = c("[none]", cols), selected = "[none]")
      pc <- grep("^(arm|trt|treat|group|cohort|dose)", cols, ignore.case = TRUE, value = TRUE)
      updateSelectInput(session, "panelcol", choices = cols, selected = if(length(pc) > 0) pc[1] else cols[1])
    })

    # Prepared data and plot (only updated when the button is pressed)
    prepped <- eventReactive(input$make, {
      d <- dat()
      if(is.null(d)){
        myalert("Select a dataset first (the data folder of the project is empty?)", type = "error")
        return(NULL)
      }
      res <- tryCatch(spag_prep(d, input$idcol, input$timecol, input$dvcol, obs_only = input$obsonly,
                                subset = input$subset, log_y = input$logy), error = function(e) e)
      if(inherits(res, "error")){
        myalert(conditionMessage(res), type = "error")
        return(NULL)
      }
      npanel <- switch(input$layout,
                       each  = nlevels(res[[input$idcol]]),
                       group = if(nzchar(input$panelcol) && input$panelcol %in% names(res)) length(unique(res[[input$panelcol]])) else 1,
                       1)
      list(data = res, layout = input$layout, ncol = input$ncol, panelh = input$panelh, height = input$plheight, npanel = npanel)
    })

    plt <- eventReactive(input$make, {
      p <- prepped(); req(p)
      tryCatch(spag_plot(p$data, input$idcol, input$timecol, input$dvcol, colour = input$colour,
                         layout = input$layout, panel = input$panelcol, ncol = input$ncol, scales = input$scales,
                         points = input$points, lines = input$lines, alpha = input$alpha, size = input$size,
                         log_y = input$logy, title = input$ptitle, xlab = input$xlab, ylab = input$ylab,
                         legend = input$legend),
               error = function(e){myalert(conditionMessage(e), type = "error"); NULL})
    })

    plheight <- function(){
      p <- prepped()
      if(is.null(p)) return(100)
      spag_height(p$layout, p$npanel, p$ncol, p$height, p$panelh)
    }
    output$plotout <- renderPlot({
      p <- plt(); req(p)
      print(p)
    }, height = plheight, res = 100)

    output$info <- renderText({
      p <- prepped(); req(p)
      d <- p$data
      txt <- paste0(nlevels(d[[input$idcol]]), " subjects, ", nrow(d), " observations, time range ",
                    format(min(d[[input$timecol]])), " to ", format(max(d[[input$timecol]])), ".")
      nd <- attr(d, "dropped_log")
      if(!is.null(nd) && nd > 0) txt <- paste0(txt, " ", nd, " record(s) with a value <= 0 left out (log scale).")
      txt
    })

    output$dlpng <- downloadHandler(
      filename = function() paste0("spaghetti_", tools::file_path_sans_ext(input$ds), ".png"),
      content = function(file){
        p <- plt(); req(p)
        ggplot2::ggsave(file, p, width = 9, height = plheight() / 100 * 1.0, dpi = 150, limitsize = FALSE)
      }
    )
  })
}
