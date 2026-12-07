#------------------------------------------ module_compare_ui ------------------------------------------
#' Model comparison module for UI
#'
#' @description Shiny module to compare models in tables: fit summary (OFV, AIC, BIC, likelihood ratio test)
#' and parameter estimates side by side.
#'
#' @param id Module id
#'
#' @export
#' @return A list of html tags used for th UI of the app
module_compare_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(width = 3, title = "Settings", status = "lightblue", solidHeader = TRUE,
        selectInput(ns("cmpLst"), "Models to compare (at least two)", "", multiple = TRUE, size = 10, selectize = FALSE),
        selectInput(ns("cmpRef"), "Reference model", ""),
        checkboxInput(ns("cmpDiff"), "Show % difference with reference", TRUE),
        checkboxInput(ns("cmpBsv"), "Include BSV (CV%)", FALSE),
        checkboxInput(ns("cmpBt"), "Back-transformed estimates", FALSE),
        checkboxInput(ns("cmpKey"), "Match names ignoring a leading t/l (tcl = lcl)", TRUE),
        actionButton(ns("cmpRefresh"), "Refresh", icon = icon("arrows-rotate"))
      ),
      tabBox(width = 9, title = "", id = ns("cmptabs"),
        tabPanel("Fit summary",
          DT::DTOutput(ns("sumtbl")),
          helpText("dOFV, dAIC and dBIC are the model minus the reference (negative is better). The likelihood ratio test compares the reference with a model that has more estimated parameters and is only valid for nested models with the same data and estimation method. OFV values from different methods or data are not comparable."),
          downloadButton(ns("dlsum"), "Download csv")
        ),
        tabPanel("Parameters",
          DT::DTOutput(ns("partbl")),
          helpText("Estimates and %RSE of every model next to each other. The difference is the percentage change relative to the reference model."),
          downloadButton(ns("dlpar"), "Download csv")
        )
      )
    )
  )
}

#------------------------------------------ module_compare_server ------------------------------------------
#' Model comparison module for server
#'
#' @param id Module id
#' @param r reactive values object that is defined top-level
#'
#' @export
#' @return No return value, called for side effects
module_compare_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    proj <- reactiveVal(NULL)
    refresh <- function(){
      p <- get_proj(r$this_wd)
      proj(p)
      withres <- names(p)[vapply(p, function(x) !is.null(x$results), logical(1)) & names(p) != "meta"]
      updateSelectInput(session, "cmpLst", choices = sort(withres), selected = intersect(isolate(input$cmpLst), withres))
    }
    observeEvent(r$active_tab, {if(identical(r$active_tab, "cmp")) refresh()}, ignoreInit = TRUE)
    observeEvent(input$cmpRefresh, refresh())
    observe({
      sel <- input$cmpLst
      updateSelectInput(session, "cmpRef", choices = sel, selected = if(isTRUE(isolate(input$cmpRef) %in% sel)) isolate(input$cmpRef) else sel[1])
    })

    summ <- reactive({
      req(length(input$cmpLst) >= 2, input$cmpRef, proj())
      cmp_summary(proj(), input$cmpLst, input$cmpRef, r$this_wd)
    })
    pars <- reactive({
      req(length(input$cmpLst) >= 2, input$cmpRef, proj())
      cmp_params(proj(), input$cmpLst, input$cmpRef, backt = input$cmpBt, bsv = input$cmpBsv, keymatch = input$cmpKey, diff = input$cmpDiff)
    })

    output$sumtbl <- DT::renderDT({
      d  <- summ()
      DT::datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 50, scrollX = TRUE)) %>%
        DT::formatRound(intersect(c("OFV", "dOFV", "AIC", "dAIC", "BIC", "dBIC", "CondNr", "Runtime"), names(d)), 2) %>%
        DT::formatSignif("LRT_p", 3)
    })
    output$partbl <- DT::renderDT({
      d <- pars()
      num <- names(d)[vapply(d, is.numeric, logical(1))]
      DT::datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 100, scrollX = TRUE)) %>%
        DT::formatSignif(num, 4)
    })
    output$dlsum <- downloadHandler(filename = function() "model_comparison_fit.csv", content = function(file) utils::write.csv(summ(), file, row.names = FALSE))
    output$dlpar <- downloadHandler(filename = function() "model_comparison_parameters.csv", content = function(file) utils::write.csv(pars(), file, row.names = FALSE))
  })
}
