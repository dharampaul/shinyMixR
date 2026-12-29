# shinyMixR (fork) development version

- New 'Data import' tab (`module_data_ui`/`module_data_server`): load csv, text, excel, xpt, sas7bdat or rds files (or an existing
  project dataset), transform the data with a replayable list of steps (convert, set to missing, filter, derive, rename, drop, sort, cell edits),
  map columns to the standard NONMEM names, run basic checks and save the result as `data/<name>.rds` together with a reproducing script.
- 'New model' dialog can now build a model from options (1-3 compartments, oral or IV, linCmt or ODE, residual error model,
  BSV on chosen parameters, initial values, estimation method, dataset) with a live code preview; the templates are still available
  (`R/model_builder.r`).
- New 'Model comparison' tab (`module_compare_ui`/`module_compare_server`): fit summary table (OFV, dOFV, npar, AIC, BIC, likelihood ratio test,
  condition number, runtime) and numeric parameter table with all models side by side and % difference with a reference (`R/compare_utils.r`).
- Helper functions for the data tab are in `R/data_utils.r`, tests in `tests/testthat/test-data_utils.R`.

# shinyMixR 0.5.3

- This version implements fixes for the new `ggplot2` 5.0 package

# shinyMixR 0.5.2

- This version implements fixes for the new `ggplot2` 4.0 package

# shinyMixR 0.5.1

- This version implements fixes for the new `nlmixr2` 4.0 package

# shinyMixR 0.5

This version is a preview version of the package. The main changes are:

- Refactoring of the code to remove global assignments and implement use of reactiveValues.
- Added codecoverage to the package.
- Added a new testing structure to the package including `shinytest2` for automated testing of the app.
- Improved documentation to prepare for CRAN submission.

# shinyMixR 0.4

Within this version some updates have been implemented, see below the most important changes:

- Implemented shiny modules for the back-bone structure of the app
- Used the bs4Dash package to create the dashboard instead of shinydashboard
- Added more functionality to the existing widgets and included new widgets:
  - in parameter table provide options to include BSV, shrinkage and back-transformation
  - in gof plots added the option to subset and perform pre-coding, adjust plot size and option to color by a variable
  - in fit plots added the option to subset and perform pre-coding, adjust plot size and more options to select variables and adjust scaling
  - Added a data exploration widget to create exploratory (interactive) plots and show underlying data
- Moved the scripting functionality from a widget to a button in the overview and added options to include arguments for scripts
- Moved the reporting functionality from a widget to a button in the overview

# shinyMixR 0.3

Within this version some updates have been implemented, see below the most important changes:

- Applied different style for the shinydashboard
- Corrected behaviour of some modals
- Support for both the original nlmixr package (for backwards compatibility) and the latest nlmixr2 package


# shinyMixR 0.2

Within this version some major updates have been implemented, see below the most important changes:

- Complete new structure of the app using a template system for ui/server and the widgets. This was implemented to make it easier to maintain and extend the package
- Omit filebrowser functionality, this lead to confusion and works slowly. Also could not properly browse from root. This is now handled by providing location in run_shinymixr
- Switched from shinyBS to shiny for modals (latest shiny version does not play well with shinyBS!)
- Improved way of adapting meta data in overview widget
- Improved way of getting meta data from models (making startup of app appr. 10 times faster)
- Automatic output redirecting to app for run model and scripts
- Omitted duplicate model functionality as this practically the same as the save as functionality

# shinyMixR 0.1.4

Various bug fixes and new features are included. Most important adaptations are listed below:

- Various adaptations to work with the 1.0 version of nlmixr
- Inclusion of file browser, it is now possible to switch between projects using the 'Project selection' button. This button will open up a file browser to navigate to different projects. This is new functionality that does not break existing projects, so starting the app from the current location will show the project in that location
- Possibility to start the application using batch/bash scripts (available in the shortcut directory in github repo)
- Within the edit widget it is possible to use 'save as'
- Within the run model widget is is possible to in/exclude CWRES and NPDE in the output

# shinyMixR 0.1.3

First github release

# shinyMixR 0.1.1 - 0.1.2

Development versions of the package (not released on github)

* New tab "Spaghetti plot" (after "Data import"): concentration-time profiles of a project dataset, as one graph for all subjects, a separate graph for each subject, or panels per group (e.g. arm) with several subjects each; optional colouring, number of panel columns, log scale, subset and PNG download (`R/spaghetti_utils.r`, `R/module_spaghetti.R`).

* Fit plots: the number of panel columns (and, for xpose plots, rows per page) can be set.

* New tab "ggPMX report": creates a diagnostic report (Word, HTML or PDF) of a fitted model with ggPMX (`pmx_nlmixr` + `pmx_report`), saved in `reports/<model>/`.

