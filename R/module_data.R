#------------------------------------------ module_data_ui ------------------------------------------
#' Data import and transformation module for UI
#'
#' @description Shiny module to load a dataset (csv, text, excel, xpt, sas7bdat or rds), transform it,
#' map the columns to the standard names and save it in the data folder of the project.
#'
#' @param id Module id
#'
#' @export
#' @return A list of html tags used for th UI of the app
module_data_ui <- function(id) {
  ns <- NS(id)
  cond <- function(inp, vals) sprintf("[%s].indexOf(input['%s']) > -1", paste0("'", vals, "'", collapse = ","), ns(inp))
  tagList(
    fluidRow(
      tabBox(width = 4, title = "", id = ns("datatabs"),
        #---- 1. source
        tabPanel("1 Source",
          radioButtons(ns("srctype"), NULL, c("Upload a file" = "upload", "Project dataset" = "project"), inline = TRUE),
          conditionalPanel(cond("srctype", "upload"),
            fileInput(ns("file"), "File (csv, txt, xlsx, xls, xpt, sas7bdat, rds)", accept = paste0(".", dm_exts)),
            fluidRow(
              column(6, selectInput(ns("sep"), "Delimiter (text files)", c("auto" = "auto", "comma" = ",", "semicolon" = ";", "tab" = "\t", "pipe" = "|"))),
              column(6, textInput(ns("sheet"), "Excel sheet (name or number)", "1"))
            ),
            textInput(ns("nas"), "Read as missing (comma separated, empty is always missing)", ".,NA")
          ),
          conditionalPanel(cond("srctype", "project"),
            selectInput(ns("projds"), "Dataset in the data folder of the project", choices = ""),
            actionButton(ns("refresh"), "Refresh list", icon = icon("rotate"))
          ),
          br(), br(),
          actionButton(ns("load"), "Load data", icon = icon("upload")),
          hr(),
          verbatimTextOutput(ns("srcinfo"))
        ),
        #---- 2. transform
        tabPanel("2 Transform",
          selectInput(ns("stype"), "Add a step",
                      c("Convert columns to numeric" = "numeric", "Set values to missing" = "na", "Keep rows where..." = "filter",
                        "New column" = "derive", "Rename a column" = "rename", "Drop columns" = "drop", "Sort rows" = "sort")),
          conditionalPanel(cond("stype", c("numeric", "na", "drop", "sort")),
            selectInput(ns("scols"), "Column(s)", choices = "", multiple = TRUE)),
          conditionalPanel(cond("stype", "na"),
            textInput(ns("svalues"), "Values to set to missing (comma separated)", ".,NA,-99")),
          conditionalPanel(cond("stype", "filter"),
            textInput(ns("sexpr_f"), "Condition (rows where TRUE are kept)", "", placeholder = "EVID == 1 | !is.na(DV)")),
          conditionalPanel(cond("stype", "derive"),
            textInput(ns("sname"), "Name of the new (or overwritten) column", ""),
            textInput(ns("sexpr_d"), "Expression", "", placeholder = "ave(TIME, ID, FUN = function(x) x - min(x))"),
            tags$div(style = "color:#888; font-size:12px; margin:-8px 0 10px 0; line-height:1.5;",
              tags$div(tags$b("Operators: "), "+  -  *  /  ^  %%(modulo)  %/%(integer division)  log()  exp()  sqrt()  abs()  round(x, 2)"),
              tags$div(tags$b("Compare / logic: "), "==  !=  <  >  <=  >=  &  |  !  is.na()  %in% c(1, 2)"),
              tags$div(tags$b("Conditional: "), "ifelse(DV > 0, DV, NA)"),
              tags$div(tags$b("Per subject: "), "ave(TIME, ID, FUN = min)  |  cumsum(AMT)"),
              tags$div(tags$b("Text: "), "paste(STUDY, ID, sep = \"-\")  |  paste0(\"S\", ID)  |  as.numeric(...)")
            )),
          conditionalPanel(cond("stype", "rename"),
            selectInput(ns("sfrom"), "Column", choices = ""),
            textInput(ns("sto"), "New name", "")),
          helpText("Expressions use the column names directly (base R, e.g. ifelse, ave, cumsum, as.numeric)."),
          actionButton(ns("addstep"), "Add step", icon = icon("plus")),
          hr(),
          strong("Steps (replayed in this order on the loaded data)"),
          tableOutput(ns("steps")),
          fluidRow(
            column(4, selectInput(ns("delidx"), "Step no.", choices = "")),
            column(8, br(), actionButton(ns("delstep"), "Remove step"), actionButton(ns("undo"), "Undo last"), actionButton(ns("clear"), "Clear all"))
          ),
          helpText("Cell edits made in the table on the right are added as steps as well.")
        ),
        #---- 3. columns
        tabPanel("3 Columns",
          helpText("Choose which of your columns is the standard (NONMEM style) column. Leave empty to keep a column as is."),
          uiOutput(ns("mapui")),
          textOutput(ns("mapwarn"))
        ),
        #---- 4. save
        tabPanel("4 Save",
          textInput(ns("outname"), "Dataset name", ""),
          helpText("Use this name in the model file, e.g. data = \"name\". The data are saved as name.rds in the data folder of the project, together with name.transform.R that reproduces the steps."),
          checkboxInput(ns("wcsv"), "Also write a csv file", FALSE),
          checkboxInput(ns("force"), "Save even if the checks show errors", FALSE),
          actionButton(ns("save"), "Save to project", icon = icon("floppy-disk"))
        )
      ),
      tabBox(width = 8, title = "", id = ns("datatabs2"),
        tabPanel("Transformed data", helpText("Double-click a cell to edit it."), DT::DTOutput(ns("tbl"))),
        tabPanel("Data after column mapping", DT::DTOutput(ns("tblm"))),
        tabPanel("Checks", DT::DTOutput(ns("chk"))),
        tabPanel("Script", verbatimTextOutput(ns("script")))
      )
    )
  )
}

#------------------------------------------ module_data_server ------------------------------------------
#' Data import and transformation module for server
#'
#' @param id Module id
#' @param r reactive values object that is defined top-level
#'
#' @export
#' @return No return value, called for side effects
module_data_server <- function(id, r) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rv <- reactiveValues(raw = NULL, steps = list(), src = NULL)
    datadir <- function() file.path(r$this_wd, "data")

    # List of datasets in the project
    refresh_ds <- function(){
      f <- list.files(datadir(), pattern = "\\.(rds|csv)$", ignore.case = TRUE)
      updateSelectInput(session, "projds", choices = f)
    }
    observeEvent(r$active_tab, {if(identical(r$active_tab, "data")) refresh_ds()}, ignoreInit = TRUE)
    observeEvent(input$refresh, refresh_ds())

    # Load data
    observeEvent(input$load, {
      na <- unique(c("", trimws(strsplit(input$nas, ",", fixed = TRUE)[[1]])))
      if(input$srctype == "upload"){
        req(input$file)
        path <- input$file$datapath
        nm   <- input$file$name
      }else{
        req(input$projds)
        path <- file.path(datadir(), input$projds)
        nm   <- input$projds
      }
      sheet <- suppressWarnings(as.numeric(input$sheet))
      if(is.na(sheet)) sheet <- input$sheet
      res <- tryCatch(dm_read(path, ext = tolower(tools::file_ext(nm)), sheet = sheet, na = na, sep = input$sep), error = function(e) e)
      if(inherits(res, "error")){
        myalert(paste("Could not read the data:", conditionMessage(res)), type = "error")
        return()
      }
      rv$raw   <- res
      rv$steps <- list()
      rv$src   <- list(name = nm, sheet = sheet, na = na, sep = input$sep)
      updateTextInput(session, "outname", value = dm_safe_name(tools::file_path_sans_ext(nm)))
    })

    output$srcinfo <- renderText({
      if(is.null(rv$raw)) "No data loaded" else sprintf("%s\n%d rows x %d columns loaded", rv$src$name, nrow(rv$raw), ncol(rv$raw))
    })

    # Transformed data (replay of all steps)
    tr   <- reactive({req(rv$raw); dm_apply_steps(rv$raw, rv$steps)})
    cols <- reactive(names(tr()$data))
    observe({
      cl  <- cols()
      cur <- isolate(input$scols)
      updateSelectInput(session, "scols", choices = cl, selected = cur[cur %in% cl])
      updateSelectInput(session, "sfrom", choices = cl)
    })

    # Add, remove steps
    observeEvent(input$addstep, {
      req(rv$raw)
      s <- switch(input$stype,
        numeric = list(type = "numeric", cols = input$scols),
        na      = list(type = "na", cols = input$scols, values = input$svalues),
        filter  = list(type = "filter", expr = input$sexpr_f),
        derive  = list(type = "derive", name = trimws(input$sname), expr = input$sexpr_d),
        rename  = list(type = "rename", from = input$sfrom, to = trimws(input$sto)),
        drop    = list(type = "drop", cols = input$scols),
        sort    = list(type = "sort", cols = input$scols))
      if(input$stype %in% c("numeric", "na", "drop", "sort") && length(input$scols) == 0){
        myalert("Select at least one column", type = "error")
        return()
      }
      new <- c(rv$steps, list(s))
      res <- dm_apply_steps(rv$raw, new)
      if(!is.null(res$error)){
        myalert(res$error, type = "error")
        return()
      }
      rv$steps <- new
    })
    observeEvent(input$tbl_cell_edit, {
      info <- input$tbl_cell_edit
      d    <- tr()$data
      s    <- list(type = "edit", row = as.integer(info$row), col = names(d)[info$col + 1], value = as.character(info$value))
      new  <- c(rv$steps, list(s))
      res  <- dm_apply_steps(rv$raw, new)
      if(!is.null(res$error)){
        myalert(res$error, type = "error")
        DT::reloadData(DT::dataTableProxy("tbl"), resetPaging = FALSE)
        return()
      }
      rv$steps <- new
    })
    observe(updateSelectInput(session, "delidx", choices = seq_along(rv$steps)))
    observeEvent(input$delstep, {
      req(length(rv$steps) > 0, input$delidx)
      new <- rv$steps[-as.integer(input$delidx)]
      res <- dm_apply_steps(rv$raw, new)
      if(!is.null(res$error)) myalert(paste("Removing this step breaks a later step.", res$error), type = "error") else rv$steps <- new
    })
    observeEvent(input$undo, {req(length(rv$steps) > 0); rv$steps <- rv$steps[-length(rv$steps)]})
    observeEvent(input$clear, rv$steps <- list())

    output$steps <- renderTable({
      if(length(rv$steps) == 0) return(data.frame(Step = integer(0), Description = character(0)))
      data.frame(Step = seq_along(rv$steps), Description = vapply(rv$steps, dm_step_label, character(1)))
    })

    # Column mapping
    output$mapui <- renderUI({
      req(rv$raw)
      cl    <- cols()
      guess <- dm_guess_map(cl)
      tagList(lapply(dm_std_cols, function(std){
        cur <- isolate(input[[paste0("map_", std)]])
        sel <- if(!is.null(cur) && cur %in% c("", cl)) cur else guess[[std]]
        selectInput(ns(paste0("map_", std)), std, choices = c("", cl), selected = sel)
      }))
    })
    mapv <- reactive({
      vapply(dm_std_cols, function(std){
        v <- input[[paste0("map_", std)]]
        if(is.null(v)) "" else v
      }, character(1))
    })
    output$mapwarn <- renderText({
      mv <- mapv()
      mv <- mv[nzchar(mv)]
      if(anyDuplicated(mv) > 0) paste("Warning: the same column is used for more than one standard column:", paste(unique(mv[duplicated(mv)]), collapse = ", ")) else ""
    })
    mapped <- reactive({req(rv$raw); dm_map_columns(tr()$data, mapv())})
    checks <- reactive(dm_check(mapped()))

    # Output
    output$tbl <- DT::renderDT({
      DT::datatable(tr()$data, rownames = FALSE, editable = "cell", filter = "top",
                    options = list(pageLength = 15, scrollX = TRUE, stateSave = TRUE))
    })
    output$tblm <- DT::renderDT({
      DT::datatable(mapped(), rownames = FALSE, filter = "top", options = list(pageLength = 15, scrollX = TRUE))
    })
    output$chk <- DT::renderDT({
      DT::datatable(checks(), rownames = FALSE, options = list(dom = "t", pageLength = 50)) %>%
        DT::formatStyle("Status", backgroundColor = DT::styleEqual(c("ok", "warning", "error"), c("#d4edda", "#fff3cd", "#f8d7da")))
    })
    output$script <- renderText({
      req(rv$src)
      paste(dm_script(rv$steps, rv$src, mapv(), trimws(input$outname)), collapse = "\n")
    })

    # Save to project
    do_save <- function(){
      nm <- trimws(input$outname)
      d  <- mapped()
      dir.create(datadir(), showWarnings = FALSE, recursive = TRUE)
      saveRDS(d, file.path(datadir(), paste0(nm, ".rds")))
      if(isTRUE(input$wcsv)) utils::write.csv(d, file.path(datadir(), paste0(nm, ".csv")), row.names = FALSE, na = "")
      writeLines(dm_script(rv$steps, rv$src, mapv(), nm), file.path(datadir(), paste0(nm, ".transform.R")))
      refresh_ds()
      myalert(paste0("Saved ", nm, ".rds in the data folder of the project. Use data = \"", nm, "\" in the model file."), type = "success")
    }
    observeEvent(input$save, {
      req(rv$raw)
      nm <- trimws(input$outname)
      if(!grepl("^[A-Za-z][A-Za-z0-9_.]*$", nm)){
        myalert("The dataset name must start with a letter and may only contain letters, numbers, '_' and '.'", type = "error")
        return()
      }
      if(any(checks()$Status == "error") && !isTRUE(input$force)){
        myalert("The checks show errors (see the Checks tab). Fix them or tick 'Save even if the checks show errors'.", type = "error")
        return()
      }
      if(file.exists(file.path(datadir(), paste0(nm, ".rds")))){
        showModal(modalDialog(title = "Overwrite?", paste0(nm, ".rds already exists in the data folder of the project. Overwrite it?"),
                              footer = tagList(modalButton("Cancel"), actionButton(ns("save_ok"), "Overwrite"))))
      }else{
        do_save()
      }
    })
    observeEvent(input$save_ok, {removeModal(); do_save()})
  })
}
