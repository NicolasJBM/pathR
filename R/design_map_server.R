#' @name design_map_server
#' @title Design learning paths
#' @author Nicolas Mangin
#' @description Module facilitating the design and visualization or a complete learning experience.
#' @param id Character. ID of the module to connect the user interface to the appropriate server side.
#' @param course_paths Reactive. Function containing a list of paths to the different folders and databases on local disk
#' @return Save the new or modified page in the folder "2_documents/main_language/".
#' @importFrom DiagrammeR add_edge
#' @importFrom DiagrammeR add_node
#' @importFrom DiagrammeR create_graph
#' @importFrom DiagrammeR render_graph
#' @importFrom DiagrammeR to_igraph
#' @importFrom dplyr arrange
#' @importFrom dplyr bind_rows
#' @importFrom dplyr case_when
#' @importFrom dplyr filter
#' @importFrom dplyr left_join
#' @importFrom dplyr mutate
#' @importFrom dplyr mutate_all
#' @importFrom dplyr select
#' @importFrom htmlwidgets onRender
#' @importFrom igraph layout_with_dh
#' @importFrom igraph layout_with_drl
#' @importFrom igraph layout_with_fr
#' @importFrom igraph layout_with_gem
#' @importFrom igraph layout_with_graphopt
#' @importFrom igraph layout_with_kk
#' @importFrom igraph layout_with_lgl
#' @importFrom igraph layout_with_mds
#' @importFrom igraph layout_with_sugiyama
#' @importFrom igraph vertex_attr
#' @importFrom purrr map_chr
#' @importFrom readxl read_excel
#' @importFrom rhandsontable hot_cols
#' @importFrom rhandsontable hot_context_menu
#' @importFrom rhandsontable hot_to_r
#' @importFrom rhandsontable renderRHandsontable
#' @importFrom rhandsontable rhandsontable
#' @importFrom shiny HTML
#' @importFrom shiny NS
#' @importFrom shiny moduleServer
#' @importFrom shiny observe
#' @importFrom shiny observeEvent
#' @importFrom shiny reactive
#' @importFrom shiny reactiveValues
#' @importFrom shiny renderUI
#' @importFrom shiny req
#' @importFrom shiny withMathJax
#' @importFrom shinyWidgets virtualSelectInput
#' @importFrom shinyalert shinyalert
#' @importFrom stringr fixed
#' @importFrom stringr str_remove_all
#' @importFrom stringr str_replace_all
#' @importFrom tibble tibble
#' @importFrom tidyr replace_na
#' @importFrom writexl write_xlsx
#' @export

design_map_server <- function(id, course_paths = NULL){
  ns <- shiny::NS(id)
  shiny::moduleServer(id, function(input, output, session) {
    
    definition <- NULL
    destination <- NULL
    equation <- NULL
    fillcolor <- NULL
    fontcolor <- NULL
    label <- NULL
    origin <- NULL
    topic <- NULL
    shape <- NULL
    simplelab <- NULL
    tooltip <- NULL
    code <- NULL
    
    # Load the conceptual definitions and map
    
    defpath <- shiny::reactive({
      shiny::req(base::length(course_paths()) == 2)
      base::paste0(course_paths()$subfolders$databases, "/definitions.xlsx")
    })
    
    classpath <- shiny::reactive({
      shiny::req(base::length(course_paths()) == 2)
      base::paste0(course_paths()$subfolders$databases, "/classifications.xlsx")
    })
    
    mappath <- shiny::reactive({
      shiny::req(base::length(course_paths()) == 2)
      base::paste0(course_paths()$subfolders$databases, "/conceptual_map.xlsx")
    })
    
    
    reactval <- shiny::reactiveValues()
    
    shiny::observe({
      shiny::req(base::length(course_paths()) == 2)
      
      if (base::file.exists(defpath())){
        defdata <- readxl::read_excel(defpath(), col_types = "text")
      } else {
        defdata <- tibble::tibble(
          id = "",
          label = "",
          definition = "",
          equation = "",
          fillcolor = "",
          fontcolor = "",
          id_fr = "",
          label_fr = "",
          definition_fr = "",
          equation_fr = ""
        )
      }
      
      if (base::file.exists(classpath())){
        classdata <- readxl::read_excel(classpath(), col_types = "text") |>
          dplyr::mutate_all(base::as.character) |>
          dplyr::arrange(code)
      } else {
        classdata <- tibble::tibble(
          id = "",
          simplified = "",
          aggregated = "",
          code = "",
          format = "",
          theme = "",
          topic = "",
          subtopic = "",
          totals_en = "",
          totals_fr = ""
        )
      }
      
      
      if (base::file.exists(mappath())){
        mapdata <- readxl::read_excel(mappath(), col_types = "text")
      } else {
        mapdata <- tibble::tibble(
          origin = "",
          destination = "",
          correlation = "",
          explanation = "",
          explanation_fr = ""
        )
      }
      
      reactval$defdata <- defdata
      reactval$classdata <- classdata
      reactval$mapdata <- mapdata
    })
    
    
    # Create a selection list based on topic, origin or destination of the conceptual map
    
    output$select_topic <- shiny::renderUI({
      shiny::req(base::nrow(reactval$classdata) > 0)
      topics <- base::unique(reactval$classdata$topic)
      shinyWidgets::virtualSelectInput(
        inputId = ns("slcttopic"),
        label = "Select topics:", 
        choices = topics,
        selected = topics,
        multiple = TRUE, 
        width = "100%"
      )
    })
    
    mapaftertopic <- shiny::reactive({
      shiny::req(!base::is.null(input$slcttopic))
      shiny::req(base::nrow(reactval$mapdata) > 0)
      ids <- reactval$classdata |>
        dplyr::filter(topic %in% input$slcttopic) |>
        dplyr::select(id) |>
        base::unlist() |>
        base::as.character()
      reactval$mapdata |>
        dplyr::filter(origin %in% ids | destination %in% ids)
    })
    
    output$select_node <- shiny::renderUI({
      shiny::req(!base::is.null(mapaftertopic()))
      concepts <- base::unique(c(mapaftertopic()$origin, mapaftertopic()$destination))
      shinyWidgets::virtualSelectInput(
        inputId = ns("slctconcept"),
        label = "Select concepts:", 
        choices = concepts,
        selected = concepts,
        multiple = TRUE, 
        width = "100%"
      )
    })
    
    mapafterconcepts <- shiny::reactive({
      shiny::req(!base::is.null(mapaftertopic()))
      shiny::req(!base::is.null(input$slctconcept))
      mapaftertopic() |>
        dplyr::filter((origin %in% input$slctconcept | destination %in% input$slctconcept))
    })
    
    
    # Display the conceptual map
    
    output$conceptmap <- shiny::renderUI({
      shiny::req(!base::is.null(mapafterconcepts()))
      shiny::req(base::nrow(mapafterconcepts()) > 0)
      shiny::req(base::length(input$slctconcept) > 0)
      
      conceptmap <- DiagrammeR::create_graph()
      
      nodes <- reactval$defdata |>
        dplyr::filter(id %in% input$slctconcept) |>
        dplyr::select(id, label, definition, equation, fillcolor, fontcolor)
      
      prepare_latex <- function(x) {
        x <- stringr::str_replace_all(x, "\\$", " $$ ")
        x <- base::gsub("\\\\", "\\\\\\\\\\\\\\\\", x)
        x <- base::trimws(x)
        return(x)
      }
      
      nodes <- nodes |>
        tidyr::replace_na(base::list(equation = " ")) |>
        dplyr::mutate(
          shape = "ellipse",
          simplelab = base::paste0("<b>", label, "</b><br>"),
          tooltip = base::paste(simplelab, definition, sep = "\n\n"),
          equation = purrr::map_chr(equation, prepare_latex),
          tooltip = base::paste(tooltip, equation, sep = "\n\n"),
          tooltip = stringr::str_remove_all(tooltip, stringr::fixed("*")),
          tooltip = stringr::str_replace_all(tooltip, stringr::fixed("'"), "`")
        ) |>
        dplyr::select(id, label, shape, equation, tooltip, fillcolor, fontcolor)
      
      
      for (i in base::seq_len(base::nrow(nodes))) {
        conceptmap <- DiagrammeR::add_node(
          conceptmap,
          label = nodes[[i,'id']]
        )
      }
      
      
      conceptmap$nodes_df <- conceptmap$nodes_df |>
        dplyr::mutate(
          shape = nodes$shape,
          width = 0.75 * input$defnodecoeff,
          height = 0.5 * input$defnodecoeff,
          fontsize = base::ceiling(12 * input$deffontcoeff),
          color = "black",
          fillcolor = nodes$fillcolor,
          fontcolor = nodes$fontcolor,
          penwidth = 1,
          tooltip = nodes$tooltip,
          concept = nodes$id
        )
      
      
      
      edges <- mapafterconcepts() |>
        dplyr::filter(origin %in% nodes$id, destination %in% nodes$id)
      
      for (i in base::seq_len(base::nrow(edges))) {
        conceptmap <- DiagrammeR::add_edge(
          conceptmap,
          from = edges$origin[[i]],
          to = edges$destination[[i]]
        )
      }
      
      conceptmap$edges_df <- conceptmap$edges_df |>
        dplyr::mutate(
          penwidth = 3 * input$defedgecoeff,
          color = dplyr::case_when(edges$correlation == "P" ~ "#00CC0099", TRUE ~ "#CC000099"),
          tooltip = edges$explanation
        )
      
      layout_basis <- DiagrammeR::to_igraph(conceptmap)
      
      base::set.seed(input$defseed)
      
      if (input$slctlayout == "dh"){
        layout <- igraph::layout_with_dh(layout_basis)
      } else if (input$slctlayout == "drl") {
        layout <- igraph::layout_with_drl(layout_basis)
      } else if (input$slctlayout == "fr") {
        layout <- igraph::layout_with_fr(layout_basis)
      } else if (input$slctlayout == "gem") {
        layout <- igraph::layout_with_gem(layout_basis)
      } else if (input$slctlayout == "graphopt") {
        layout <- igraph::layout_with_graphopt(layout_basis)
      } else if (input$slctlayout == "sugiyama") {
        layout <- igraph::layout_with_sugiyama(layout_basis)
        layout <- layout$layout
      } else if (input$slctlayout == "lgl") {
        layout <- igraph::layout_with_lgl(layout_basis)
      } else if (input$slctlayout == "mds") {
        layout <- igraph::layout_with_mds(layout_basis)
      } else {
        layout <- igraph::layout_with_kk(layout_basis)
      }
      
      outcome_properties <- tibble::tibble(
        concept = igraph::vertex_attr(layout_basis, "concept"),
        x = layout[,1],
        y = layout[,2]
      )
      conceptmap$nodes_df <- conceptmap$nodes_df |>
        dplyr::left_join(outcome_properties, by = "concept")
      
      widget <- DiagrammeR::render_graph(
        conceptmap,
        width = "1250px",
        height = "650px"
      )
      
      # Add custom HTML tooltip
      widget <- htmlwidgets::onRender(
        widget,
        '
        function(el, x) {
      
          var tip = document.createElement("div");
      
          Object.assign(tip.style, {
            position: "fixed",
            display: "none",
            background: "white",
            border: "1px solid #ccc",
            borderRadius: "6px",
            padding: "12px 16px",
            zIndex: "99999",
            boxShadow: "0 3px 10px rgba(0,0,0,0.15)",
            maxWidth: "650px",
            pointerEvents: "none"
          });
      
          document.body.appendChild(tip);
      
          el.querySelectorAll("g.node").forEach(function(node) {
      
            var link = node.querySelector("a");
      
            if (!link) return;
      
            var content =
              link.getAttributeNS(
                "http://www.w3.org/1999/xlink", "title"
              ) ||
              link.getAttribute("xlink:title") ||
              link.getAttribute("title");
      
            if (!content) return;
      
            link.removeAttribute("xlink:title");
            link.removeAttribute("title");
      
            node.addEventListener("mouseenter", function(e) {
      
              tip.innerHTML = content;
              tip.style.display = "block";
      
              // MathJax 2 rendering
              if (window.MathJax && MathJax.Hub) {
      
                MathJax.Hub.Queue([
                  "Typeset",
                  MathJax.Hub,
                  tip
                ]);
      
              }
      
            });
      
            node.addEventListener("mousemove", function(e) {
      
              tip.style.left = (e.clientX + 15) + "px";
              tip.style.top = (e.clientY + 15) + "px";
      
            });
      
            node.addEventListener("mouseleave", function() {
      
              tip.style.display = "none";
      
            });
      
          });
      
        }
        '
      )
      
      shiny::withMathJax(widget)
    })
    
    # Display a table where the concepts can be edited
    
    output$editconcepts <- rhandsontable::renderRHandsontable({
      shiny::req(base::length(input$slctconcept) > 0)
      shiny::req(!base::is.null(input$slctconcept))
      
      if (input$slctinmap == "Yes"){
        definitions <- reactval$defdata |>
          dplyr::filter(id %in% input$slctconcept)
      } else {
        definitions <- reactval$defdata
      }
      
      definitions |>
        rhandsontable::rhandsontable(
          height = 500, width = "100%", rowHeaders = NULL, stretchH = "all"
        ) |>
        rhandsontable::hot_cols(
          colWidths = c("5%","10%","20%","10%","5%","5%","5%","10%","20%","10%")
        ) |>
        rhandsontable::hot_context_menu(
          allowRowEdit = TRUE, allowColEdit = FALSE
        )
    })
    
    shiny::observeEvent(input$refreshconcept, {
      shiny::req(base::length(input$slctconcept) > 0)
      
      newconcepts <- rhandsontable::hot_to_r(input$editconcepts) |>
        dplyr::mutate_all(base::as.character)
      
      oldconcepts <- reactval$defdata |>
        dplyr::filter(!(id %in% input$slctconcept))
      
      concepts <- dplyr::bind_rows(newconcepts, oldconcepts) |>
        dplyr::left_join(dplyr::select(reactval$classdata, id, code), by = "id") |>
        dplyr::arrange(code) |>
        dplyr::select(-code)
      
      reactval$defdata <- concepts
    })
    
    # Display a table where the classifications can be edited
    
    output$editclassifications <- rhandsontable::renderRHandsontable({
      reactval$classdata |>
        dplyr::mutate(id = base::factor(id, levels = reactval$defdata$id)) |>
        rhandsontable::rhandsontable(
          height = 500, width = "100%", rowHeaders = NULL, stretchH = "all"
        ) |>
        rhandsontable::hot_cols(
          colWidths = c("10%","10%","10%","10%","10%","10%","10%","10%","10%","10%")
        ) |>
        rhandsontable::hot_context_menu(
          allowRowEdit = TRUE, allowColEdit = FALSE
        )
    })
    
    shiny::observeEvent(input$refreshclassification, {
      
      classifications <- rhandsontable::hot_to_r(input$editclassifications) |>
        dplyr::mutate_all(base::as.character) |>
        dplyr::arrange(code)
      
      reactval$classdata <- classifications
    })
    
    
    # Display a table where the relatioships between concepts can be edited
    
    output$editrelations <- rhandsontable::renderRHandsontable({
      shiny::req(base::length(input$slctconcept) > 0)
      reactval$mapdata |>
        dplyr::filter(origin %in% input$slctconcept | destination %in% input$slctconcept) |>
        dplyr::mutate(
          origin = base::factor(origin, levels = reactval$defdata$id),
          destination = base::factor(destination, levels = reactval$defdata$id)
        ) |>
        rhandsontable::rhandsontable(
          height = 500, width = "100%", rowHeaders = NULL, stretchH = "all"
        ) |>
        rhandsontable::hot_cols(
          colWidths = c("10%","10%","10%","35%","35%")
        ) |>
        rhandsontable::hot_context_menu(
          allowRowEdit = TRUE, allowColEdit = FALSE
        )
    })
    
    
    shiny::observeEvent(input$refreshrelation, {
      shiny::req(base::length(input$slctconcept) > 0)
      
      newrelations <- rhandsontable::hot_to_r(input$editrelations) |>
        dplyr::mutate_all(base::as.character)
      
      oldrelations <- reactval$mapdata |>
        dplyr::filter(!(origin %in% input$slctconcept), !(destination %in% input$slctconcept))
      
      relations <- dplyr::bind_rows(newrelations, oldrelations) |>
        dplyr::mutate(
          origin = base::factor(origin, levels = reactval$defdata$id),
          destination = base::factor(destination, levels = reactval$defdata$id)
        ) |>
        dplyr::arrange(origin, destination) |>
        dplyr::mutate_all(base::as.character)
      
      reactval$mapdata <- relations
    })
    
    
    output$checkids <- shiny::renderUI({
      
      defnotclass <- base::setdiff(reactval$defdata$id, reactval$classdata$id)
      classnotdef <- base::setdiff(reactval$classdata$id, reactval$defdata$id)
      
      base::list(
        shiny::HTML(
          base::paste0(
            base::paste0(
              "In definitions but not in classifications: ",
              base::paste(defnotclass, collapse = " | ")
            ),
            "<br><br>",
            base::paste0(
              "In classifications but not in definitions: ",
              base::paste(classnotdef, collapse = " | ")
            )
          )
        )
      )
      
    })
    
    
    shiny::observeEvent(input$savemap, {
      
      writexl::write_xlsx(reactval$defdata, path = defpath())
      writexl::write_xlsx(reactval$classdata, path = classpath())
      writexl::write_xlsx(reactval$mapdata, path = mappath())
      
      shinyalert::shinyalert(
        "Definitions, classifications and relations saved!", "Your conceptual map has been saved on your disk.",
        type = "success", inputId = "acknowledgesavemap"
      )
    })
    
  })
}
  





