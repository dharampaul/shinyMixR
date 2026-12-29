#------------------------------------------ module_ggpmx_ui ------------------------------------------
#' ggPMX report module for UI
#'
#' @description Shiny module to create a diagnostic report of a fitted model with ggPMX.
#'
#' @param id Module id
#'
#' @export
#' @return A list of html tags used for th UI of the app
module_ggpmx_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(width = 4, title = "Report settings", status = "lightblue", solidHeader = TRUE,
        selectInput(ns("rpMod"), "Model", ""),
        textInput(ns("rpName"), "Report name", ""),
        textInput(ns("rpTitle"), "Title (optional)", ""),
        radioButtons(ns("rpFormat"), "Format", c("Word" = "word", "HTML" = "html", "PDF (needs LaTeX)" = "pdf", "All" = "all"), inline = TRUE),
        selectInput(ns("rpTempl"), "ggPMX template", c("standing", "individual")),
        conditionalPanel("input.rpTempl == 'individual'", ns = ns,
          textInput(ns("rpPages"), "Pages of the individual plots", "all"),
          helpText("'all', a range such as 1:3 or a list such as 1,2,5. Each page holds a group of subjects.")),
        tags$details(tags$summary("Extra columns for the ggPMX controller (optional)"),
          textInput(ns("rpDvid"), "Endpoint column (dvid)", ""),
          textInput(ns("rpCats"), "Categorical covariates (cats), comma separated", ""),
          textInput(ns("rpStrats"), "Stratification columns (strats)", ""),
          textInput(ns("rpConts"), "Continuous covariates (conts)", ""),
          helpText("Column names of the dataset used in the fit. Only these arguments exist in pmx_nlmixr; there is no occasion argument.")),
        checkboxInput(ns("rpVpc"), "Include VPC (simulation, can take long)", FALSE),
        actionButton(ns("rpGo"), "Create report", icon = icon("file-lines")),
        helpText("The model needs a saved fit (run it with saving results on). CWRES/NPDE are only in the report when they were calculated in the run. Reports are saved in the 'reports' folder of the project.")
      ),
      box(width = 8, title = "Created reports", status = "lightblue", solidHeader = TRUE,
        selectInput(ns("rpFile"), "Report file", ""),
        downloadButton(ns("rpDl"), "Download"),
        verbatimTextOutput(ns("rpMsg"))
      )
    )
  )
}

#------------------------------------------ module_ggpmx_server ------------------------------------------
#' ggPMX report module for server
#'
#' @param id Module id
#' @param r reactive values object that is defined top-level
#'
#' @export
#' @return No return value, called for side effects
module_ggpmx_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    msg <- reactiveVal("")
    output$rpMsg <- renderText(msg())
    reports_of <- function(mod){
      list.files(file.path(r$this_wd, "reports", mod), pattern = "\\.(docx|pdf|html)$", full.names = TRUE)
    }
    show_files <- function(mod, selected = NULL){
      fl <- reports_of(mod)
      updateSelectInput(session, "rpFile", choices = stats::setNames(fl, basename(fl)), selected = selected)
    }
    observeEvent(r$active_tab, {
      if(identical(r$active_tab, "ggpmx")){
        mods <- rp_models(r$this_wd)
        updateSelectInput(session, "rpMod", choices = mods, selected = if(isTRUE(isolate(input$rpMod) %in% mods)) isolate(input$rpMod) else mods[1])
      }
    }, ignoreInit = TRUE)
    observeEvent(input$rpMod, {
      if(isTruthy(input$rpMod)){
        updateTextInput(session, "rpName", value = paste0(input$rpMod, "_report"))
        show_files(input$rpMod)
      }
    }, ignoreInit = TRUE)

    observeEvent(input$rpGo, {
      if(!isTruthy(input$rpMod)){ myalert("Select a model", type = "error"); return() }
      msg("Creating the report...")
      shinyWidgets::progressSweetAlert(session = session, id = "rpProg", title = "Creating report with ggPMX", value = 50)
      pg <- try(rp_pages(input$rpPages %||% "all"), silent = TRUE)
      if(inherits(pg, "try-error")){ myalert(conditionMessage(attr(pg, "condition")), type = "error"); return() }
      out <- try(rp_report(r$this_wd, input$rpMod, name = input$rpName, format = input$rpFormat, template = input$rpTempl,
                           title = input$rpTitle, vpc = isTRUE(input$rpVpc), which_pages = pg,
                           ctr_args = list(dvid = rp_split(input$rpDvid), cats = rp_split(input$rpCats), strats = rp_split(input$rpStrats), conts = rp_split(input$rpConts))), silent = TRUE)
      shinyWidgets::closeSweetAlert(session = session)
      if(inherits(out, "try-error")){
        msg(paste("Report failed:", conditionMessage(attr(out, "condition"))))
        myalert("The report could not be created, see the message on the right", type = "error")
      }else{
        wrn <- attr(out, "warning")
        msg(paste0("Created: ", paste(basename(out), collapse = ", "),
                   if(!is.null(wrn)) paste0("\n\nThe report was written, but ggPMX/LaTeX reported:\n", wrn, "\nCheck the report before using it.") else ""))
        show_files(input$rpMod, selected = out[1])
        myalert(if(is.null(wrn)) "Report created" else "Report created, with a warning (see the message on the right)", type = if(is.null(wrn)) "success" else "warning")
      }
    }, ignoreInit = TRUE)

    output$rpDl <- downloadHandler(
      filename = function() basename(input$rpFile),
      content  = function(file){ req(input$rpFile); file.copy(input$rpFile, file) }
    )
  })
}
