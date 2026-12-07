#------------------------------------------ module_edit_ui ------------------------------------------
#' Editor module for UI
#'
#' @description Shiny module for model editor
#'
#' @param id Module id
#' 
#' @export
#' @return A list of html tags used for th UI of the app
module_edit_ui <- function(id) {
  ns <- NS(id)
  tagList(
    selectInput(ns("editLst"),"Model(s)","",multiple=FALSE,selectize = TRUE), #c("",names(projlst)[names(projlst)!="meta"])
    shinyAce::aceEditor(ns("editor"),value="",mode="r",theme = "solarized_light",height="600px",fontSize = 14),
    actionButton(ns("newmdl"), "New Model",icon=icon("file")),
    actionButton(ns("save"), "Save Model",icon=icon("floppy-disk")),
    module_metadata_ui(ns("adapt_meta_ed"),"save"),
    actionButton(ns("updinit"), "Update inits",icon=icon("floppy-disk"))
  )
}
#------------------------------------------ module_edit_server ------------------------------------------
#' Editor module for server
#' 
#' @param id Module id
#' @param r reactive values object that is defined top-level
#' @param settings reactive value with the app settings
#' 
#' @export
#' @return No return value, called for side effects
module_edit_server <- function(id, r, settings) {
  moduleServer(id, function(input, output, session) {
    # Adapt model list based on selected project location
    observeEvent(r$active_tab, {
      if(r$active_tab=="editor"){
        updateSelectInput(session, "editLst", choices = names(r$proj_obj)[names(r$proj_obj)!="meta"],selected=input$editLst)
      }
    },ignoreInit=TRUE)

    # Adapt the settings
    observeEvent(settings(),{
      shinyAce::updateAceEditor(session, "editor", fontSize=settings()$fontedt,theme=settings()$themeedt)
    })

    # Update editor when selecting new model
    observeEvent(input$editLst,{
      shinyAce::updateAceEditor(session,"editor",value=paste(readLines(r$proj_obj[[input$editLst]]$model),collapse="\n"))
    },ignoreInit=TRUE)

    # New model: either build a model from options or use one of the templates
    newmodmodal <- function(){
      ns  <- session$ns
      ch  <- mb_choices()
      dss <- unique(tools::file_path_sans_ext(list.files(paste0(r$this_wd,"/data"), pattern = "\\.(rds|csv)$", ignore.case = TRUE)))
      cur <- if(isTruthy(input$editLst)) try(r$proj_obj[[input$editLst]]$modeleval$meta$data, silent = TRUE) else NULL
      if(is.null(cur) || inherits(cur, "try-error") || !cur %in% dss) cur <- dss[1]
      modalDialog(title = "New model", easyClose = TRUE, fade = FALSE, size = "l",
        textInput(ns("namenew"), "Name new model", value = incr_mdl(if(isTruthy(input$editLst)) paste0(input$editLst, ".r") else "run1.r", paste0(r$this_wd, "/models"))),
        radioButtons(ns("newtype"), NULL, c("Build from options" = "build", "Use a template" = "templ"), inline = TRUE),
        conditionalPanel("input.newtype == 'templ'", ns = ns,
          selectInput(ns("templnew"), "template", c("pk.1cmt.closed", "pk.1cmt.des"))
        ),
        conditionalPanel("input.newtype == 'build'", ns = ns,
          fluidRow(
            column(4,
              radioButtons(ns("newncmt"), "Compartments", ch$ncmt),
              radioButtons(ns("newabs"), "Administration", ch$abs),
              radioButtons(ns("newsolver"), "Solver", ch$solver)
            ),
            column(4,
              radioButtons(ns("newerr"), "Residual error", ch$err),
              selectInput(ns("newest"), "Estimation method", ch$est),
              selectInput(ns("newdata"), "Dataset (data folder of the project)", dss, selected = cur),
              textInput(ns("newref"), "Reference model", value = if(isTruthy(input$editLst)) input$editLst else ""),
              textInput(ns("newdesc"), "Description", value = "")
            ),
            column(4,
              uiOutput(ns("newbsvui")),
              uiOutput(ns("newinitui"))
            )
          ),
          helpText("BSV: unchecking everything keeps the defaults. Initial values are typical values on the natural scale (the model uses log-transformed parameters). Everything can be edited in the editor afterwards."),
          verbatimTextOutput(ns("newprev"))
        ),
        selectInput(ns("newfrom"), "Take initial estimates from the final estimates of (optional)",
                    c("None" = "", sub("\\.res\\.rds$", "", list.files(paste0(r$this_wd, "/shinyMixR"), pattern = "res\\.rds$")))),
        helpText("Only parameters with the same name in the new model are updated; the others keep their value."),
        footer = tagList(modalButton("Cancel"), actionButton(ns("newgo"), "Create model", icon = icon("play")))
      )
    }
    output$newbsvui <- renderUI({
      pars <- mb_params(input$newncmt %||% 1, input$newabs %||% "fo")
      checkboxGroupInput(session$ns("newbsv"), "Between subject variability on", pars, selected = intersect(c("cl", "v", "ka"), pars), inline = TRUE)
    })
    output$newinitui <- renderUI({
      pars <- mb_params(input$newncmt %||% 1, input$newabs %||% "fo")
      defi <- list(cl = 1, v = 10, ka = 1, q = 1, vp = 10, q2 = 0.5, vp2 = 20)
      tagList(strong("Initial values"),
        actionButton(session$ns("autoinit"), "Estimate from data", icon = icon("wand-magic-sparkles")),
        helpText("Uses nlmixr2autoinit on the selected dataset"),
        lapply(pars, function(p) numericInput(session$ns(paste0("newinit_", p)), p, value = defi[[p]], min = 0)))
    })
    # Initial values from the data with nlmixr2autoinit (fills the numeric inputs; values can still be changed)
    observeEvent(input$autoinit, {
      if(!isTruthy(input$newdata)){ myalert("Select a dataset first", type = "error"); return() }
      fl <- list.files(paste0(r$this_wd, "/data"), full.names = TRUE, pattern = paste0("^", input$newdata, "\\.(rds|csv)$"), ignore.case = TRUE)
      if(!length(fl)){ myalert("Dataset not found", type = "error"); return() }
      shinyWidgets::progressSweetAlert(session = session, id = "autoinitProg", title = "Estimating initial values", value = 50)
      tab <- try(ai_run(dm_read(fl[1])), silent = TRUE)
      shinyWidgets::closeSweetAlert(session = session)
      if(inherits(tab, "try-error") || is.null(tab)){
        myalert(paste("Initial values could not be estimated:", conditionMessage(attr(tab, "condition"))), type = "error"); return()
      }
      est <- ai_map(tab, input$newncmt %||% 1)
      for(p in names(est)) updateNumericInput(session, paste0("newinit_", p), value = signif(est[[p]], 4))
      myalert(paste("Initial values updated for:", paste(names(est), collapse = ", ")), type = "success")
    }, ignoreInit = TRUE)
    newspec <- reactive({
      pars <- mb_params(input$newncmt %||% 1, input$newabs %||% "fo")
      init <- lapply(stats::setNames(pars, pars), function(p) input[[paste0("newinit_", p)]])
      init <- init[!vapply(init, function(x) is.null(x) || is.na(x) || x <= 0, logical(1))]
      list(name = sub("\\.[rR]$", "", input$namenew), data = input$newdata, desc = input$newdesc, ref = input$newref, imp = 1,
           est = input$newest, ncmt = input$newncmt, abs = input$newabs, solver = input$newsolver, err = input$newerr,
           bsv = input$newbsv, init = init)
    })
    output$newprev <- renderText(paste(mb_code(newspec()), collapse = "\n"))
    observeEvent(input$newmdl,{showModal(newmodmodal())},ignoreInit=TRUE)
    observeEvent(input$newgo,{
        nm   <- sub("\\.[rR]$", "", trimws(input$namenew))
        file <- paste0(nm, ".r")
        if(!grepl("^run[0-9]*$", nm)){
          myalert("A model name has to be 'run' followed by an optional number (e.g. run2), otherwise it will not be listed", type = "error")
          return()
        }
        if(file.exists(paste0(r$this_wd,"/models/",file))){
          myalert(paste0("Model ", file, " already exists"), type = "error")
          return()
        }
        if(identical(input$newtype, "templ")){
          mdl <- try(readLines(system.file(paste0("other/",input$templnew,".r"),package="shinyMixR")))
          if(!"try-error"%in%class(mdl)) mdl <- sub("run1", nm, mdl)
        }else{
          mdl <- try(mb_code(newspec()))
        }
        if(!"try-error"%in%class(mdl)){
          dir.create(paste0(r$this_wd,"/models"), showWarnings = FALSE)
          writeLines(mdl,paste0(r$this_wd,"/models/",file))
          if(isTruthy(input$newfrom)){
            mpath <- paste0(r$this_wd,"/models/",file)
            ures  <- try(update_inits(readLines(mpath), paste0(r$this_wd,"/shinyMixR/",input$newfrom,".res.rds"), mpath))
            if("try-error"%in%class(ures)) myalert(paste0("Model created, but the initial estimates of ",input$newfrom," could not be applied"), type = "warning")
          }
          r$proj_obj <- get_proj(r$this_wd)
          updateSelectInput(session,"editLst",choices = names(r$proj_obj)[names(r$proj_obj)!="meta"],selected=nm)
          shinyAce::updateAceEditor(session,"editor",value=paste(readLines(paste0(r$this_wd,"/models/",file)),collapse="\n"))
          removeModal()
        }else{
          myalert("The model could not be created", type = "error")
        }
    })

    # Save model
    observeEvent(input$save,{
      if(input$editLst!=""){
        writeLines(input$editor,r$proj_obj[[input$editLst]]$model)
        r$proj_obj <- get_proj(r$this_wd)
        myalert("Model saved",type = "success")
      }
    },ignoreInit=TRUE)

    # Handle meta data (we need to pass the selected model as a reactive)
    selectedmodel <- reactive(input$editLst)
    selectedcont  <- reactive(input$editor)
    upd <- module_metadata_server("adapt_meta_ed","save",sellmod=selectedmodel,sellcont=selectedcont,r=r)
    observeEvent(upd(),{
      if(!is.null(upd())){
        updateSelectInput(session,"editLst",choices = names(r$proj_obj)[names(r$proj_obj)!="meta"],selected=sub("\\.[r|R]","",upd()))
        shinyAce::updateAceEditor(session,"editor",value=paste(readLines(r$proj_obj[[sub("\\.[r|R]","",upd())]]$model),collapse="\n"))
        myalert(upd(),type = "success")
      } 
    },ignoreInit=TRUE)

    # Update initial estimates
    initmodal <- function(){
      ns <- session$ns
      if(isTruthy(input$editLst)){
        selm <- tools::file_path_sans_ext(basename(r$proj_obj[[input$editLst]]$model))
        incm <- incr_mdl(basename(r$proj_obj[[input$editLst]]$model),paste0(r$this_wd,"/models"))
      }else{
        selm <- incm <- NULL
      } 
      modalDialog(title="Update initial estimates",easyClose = TRUE,size="l",
        selectInput(ns("finest"),"Final estimates from",sub("\\.res\\.rds","",list.files(paste0(r$this_wd,"/shinyMixR"),pattern="res.rds")), selected = selm, multiple=FALSE),
        textInput(ns("tosave"),"Save as",incm),
        actionButton(ns("goupdate"), "Go",icon=icon("play"))
      )
    }
    observeEvent(input$updinit,{showModal(initmodal())},ignoreInit = TRUE)
    observeEvent(input$goupdate,{
      if(isTruthy(input$finest) && isTruthy(input$tosave)){
        outnm <- paste0(sub("\\.[rR]$", "", trimws(input$tosave)), ".r")
        if(!grepl("^run[0-9]*\\.r$", outnm) || file.exists(paste0(r$this_wd,"/models/",outnm))){
          myalert("Use a new model name like run3 (it may not exist yet)", type = "error")
          return()
        }
        updateTextInput(session, "tosave", value = outnm)
        shinyWidgets::progressSweetAlert(session=session,id="updateInitProg",title="Updating initial estimates",value = 50)
        res <- try(update_inits(readLines(paste0(r$this_wd,"/models/",input$finest,".r")),
                                paste0(r$this_wd,"/shinyMixR/",input$finest,".res.rds"),
                                paste0(r$this_wd,"/models/",outnm)))
        shinyWidgets::closeSweetAlert(session = session)
        if("try-error"%in%class(res)){
          myalert(res,type = "error")
        }else{
          r$proj_obj <- get_proj(r$this_wd)
          updateSelectInput(session,"editLst",choices = names(r$proj_obj)[names(r$proj_obj)!="meta"],selected=sub("\\.[rR]$","",outnm))
          shinyAce::updateAceEditor(session,"editor",value=paste(readLines(r$proj_obj[[sub("\\.[rR]$","",outnm)]]$model),collapse="\n"))
          myalert("Initials updated",type = "success")
        }
      }else{
        myalert("No model selected to update or no output model defined",type = "error")
      }
      removeModal()
    },ignoreInit = TRUE)
  })
}
