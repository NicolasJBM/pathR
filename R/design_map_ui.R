#' @name design_map_ui
#' @title Design learning paths
#' @author Nicolas Mangin
#' @description Module facilitating the design and visualization or a complete learning experience.
#' @param id Character. ID of the module to connect the user interface to the appropriate server side.
#' @return Save the new or modified document in the original documents folder.
#' @importFrom rhandsontable rHandsontableOutput
#' @importFrom rhandsontable rHandsontableOutput
#' @importFrom shiny NS
#' @importFrom shiny actionButton
#' @importFrom shiny column
#' @importFrom shiny fluidRow
#' @importFrom shiny icon
#' @importFrom shiny numericInput
#' @importFrom shiny selectInput
#' @importFrom shiny span
#' @importFrom shiny tabPanel
#' @importFrom shiny uiOutput
#' @importFrom shinydashboard tabBox
#' @export


design_map_ui <- function(id){
  ns <- shiny::NS(id)
  base::list(
    shiny::fluidRow(
      shiny::column(
        2,
        shiny::uiOutput(ns("select_topic")),
        shiny::uiOutput(ns("select_node")),
        shiny::selectInput(
          ns("slctlayout"),
          "Select a layout:",
          choices = c("dh", "drl", "fr", "gem", "graphopt", "kk", "lgl", "mds", "sugiyama"),
          selected = "fr",
          width = "100%"
        ),
        shiny::numericInput(ns("defseed"), "Set seed", value = 1234),
        shiny::numericInput(ns("defnodecoeff"), "Node coefficient", value = 1),
        shiny::numericInput(ns("deffontcoeff"), "Font coefficient", value = 1),
        shiny::numericInput(ns("defedgecoeff"), "Edge coefficient", value = 1),
        shiny::selectInput(
          ns("slctinmap"), "In map?",
          choices = c("Yes","No"), selected = "Yes",
          width = "100%"
        ),
        shiny::tags$hr(),
        shiny::actionButton(
          ns("savemap"), "Save", icon = shiny::icon("floppy-disk"),
          style = "width:100%;color:#FFFFFF;background-color:#006633;"
        )
      ),
      shiny::column(
        10,
        shinydashboard::tabBox(
          side = "left", width = "100%",
          # Map tab
          shiny::tabPanel(
            title = shiny::span(
              shiny::icon("connectdevelop"), "Map",
              title = "Display the map of concepts and their relatioships."
            ),
            shiny::uiOutput(ns("conceptmap"))
          ),
          # definition tab
          shiny::tabPanel(
            title = shiny::span(
              shiny::icon("align-justify"), "Definitions",
              title = "Edit concepts, definitions and equations."
            ),
            shiny::actionButton(
              ns("refreshconcept"), "Update", icon = shiny::icon("rotate"),
              style = "width:100%;color:#FFFFFF;background-color:#003366;"
            ),
            rhandsontable::rHandsontableOutput(ns("editconcepts"))
          ),
          # relation tab
          shiny::tabPanel(
            title = shiny::span(
              shiny::icon("sort"), "Classifications",
              title = "Edit classifications of concepts"
            ),
            shiny::actionButton(
              ns("refreshclassification"), "Update", icon = shiny::icon("rotate"),
              style = "width:100%;color:#FFFFFF;background-color:#003366;"
            ),
            rhandsontable::rHandsontableOutput(ns("editclassifications"))
          ),
          # relation tab
          shiny::tabPanel(
            title = shiny::span(
              shiny::icon("circle-nodes"), "Relations",
              title = "Edit relationships between concepts"
            ),
            shiny::actionButton(
              ns("refreshrelation"), "Update", icon = shiny::icon("rotate"),
              style = "width:100%;color:#FFFFFF;background-color:#003366;"
            ),
            rhandsontable::rHandsontableOutput(ns("editrelations"))
          ),
          # Diagnostics tab
          shiny::tabPanel(
            title = shiny::span(
              shiny::icon("magnifying-glass"), "Diagnostics",
              title = "Check inconsistencies between tables"
            ),
            shiny::uiOutput(ns("checkids"))
          )
        )
      )
    )
  )
}

