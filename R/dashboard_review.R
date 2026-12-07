# The evidence panel is immutable. Selection, questions and citations belong
# to the individual browser session.
review_dashboard_app <- function(evidence, title = NULL, reviewer = NULL) {
  decisions <- evidence[evidence$stage == "decision", , drop = FALSE]
  if (!nrow(decisions) || anyDuplicated(decisions$series))
    stop("Review evidence must contain one decision per series.", call. = FALSE)
  ids <- decisions$series
  first <- if (any(decisions$outcome == "review")) ids[match("review", decisions$outcome)] else ids[1L]
  title <- title %||% "Seasonal adjustment review"
  tags <- htmltools::tags
  css <- system.file("css", "review_dashboard.css", package = "persephone3", mustWork = TRUE)
  ui <- shiny::fluidPage(
    title = title, class = "review-page", shiny::includeCSS(css),
    tags$head(tags$link(rel = "icon", href = "data:,"),
      tags$script(htmltools::HTML(
        "$(document).on('shiny:busy', function() { $('#ask').prop('disabled', true); })
          .on('shiny:idle', function() { $('#ask').prop('disabled', false); });"))),
    tags$header(class = "review-heading", tags$h1(title), shiny::textOutput("scope_count")),
    tags$main(class = "review-grid",
      tags$aside(class = "review-controls",
        tags$h2("Series selection"),
        shiny::selectInput("decision", "Decision", choices = c("All decisions" = "",
          sort(unique(decisions$outcome))), selected = "", selectize = FALSE),
        shiny::selectizeInput("series", "Series", choices = ids, selected = first,
          multiple = TRUE, options = list(plugins = list("remove_button"), maxOptions = length(ids))),
        tags$div(class = "review-actions",
          shiny::actionButton("use_all", "Select all matching series"),
          shiny::actionLink("clear_series", "Clear selection"))
      ),
      tags$section(class = "review-workspace",
        shiny::tabsetPanel(id = "view",
          shiny::tabPanel("Report",
            tags$section(class = "review-content",
              tags$h2("Evidence by series"),
              shiny::uiOutput("citation_focus"),
              DT::DTOutput("report_table")
            )
          ),
          shiny::tabPanel("Questions",
            tags$section(class = "review-content",
              tags$h2("Ask about the selected series"),
              if (!is.null(reviewer)) shiny::radioButtons("mode", "Answer using",
                choices = c("Saved evidence" = "report", "Configured reviewer" = "reviewer"),
                selected = "report", inline = TRUE),
              if (!is.null(reviewer)) shiny::conditionalPanel("input.mode == 'reviewer'",
                tags$p("Submitting sends your question and selected evidence to the configured reviewer.")),
              shiny::textAreaInput("question", "Question", rows = 2L, width = "100%"),
              tags$div(class = "review-actions",
                shiny::actionButton("ask", "Ask question", class = "btn-primary"),
                shiny::actionButton("reset", "Clear conversation")
              ),
              shiny::uiOutput("response", role = "region", `aria-live` = "polite")
            )
          )
        )
      )
    )
  )

  server <- function(input, output, session) {
    matching <- shiny::reactive({
      if (is.null(input$decision) || !nzchar(input$decision)) ids else
        ids[decisions$outcome == input$decision]
    })
    selection <- shiny::reactive(intersect(matching(), as.character(input$series)))
    rows <- shiny::reactive(evidence[evidence$series %in% selection(), , drop = FALSE])
    mode <- shiny::reactive(if (!is.null(reviewer) && identical(input$mode, "reviewer")) "reviewer" else "report")
    response <- shiny::reactiveVal(NULL)
    history <- shiny::reactiveVal(list())
    citation <- shiny::reactiveVal(NULL)
    note <- shiny::reactiveVal("")
    clear <- function() {
      history(list())
      response(NULL)
      citation(NULL)
      note("")
    }

    shiny::observeEvent(input$decision, {
      choices <- matching()
      keep <- intersect(as.character(input$series), choices)
      if (!length(keep)) keep <- utils::head(choices, 1L)
      shiny::updateSelectizeInput(session, "series", choices = choices, selected = keep)
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$use_all, {
      shiny::updateSelectizeInput(session, "series", selected = matching())
    })
    shiny::observeEvent(input$clear_series, {
      shiny::updateSelectizeInput(session, "series", selected = character())
    })
    shiny::observeEvent(list(selection(), mode()), clear(), priority = 10, ignoreInit = TRUE)
    shiny::observeEvent(input$reset, {
      clear()
      shiny::updateTextAreaInput(session, "question", value = "")
    })
    output$scope_count <- shiny::renderText(sprintf("%d of %d series selected", length(selection()), length(ids)))

    shiny::observeEvent(input$ask, {
      question <- trimws(input$question %||% "")
      if (!nzchar(question) || !length(selection())) {
        note(if (!nzchar(question)) "Enter a question." else "Select at least one series.")
        return()
      }
      if (nchar(question, type = "bytes") > 2000L) {
        note("Shorten the question to 2,000 bytes or fewer.")
        return()
      }
      result <- if (mode() == "reviewer") {
        shiny::withProgress(message = "Asking the configured reviewer", value = NULL,
          reviewAnswer(rows(), question, reviewer, series = selection(), history = history()))
      } else {
        reviewAnswer(rows(), question, series = selection(), history = history())
      }
      note("")
      response(list(question = question, result = result, previous = history()))
      citation(NULL)
      turn <- list(question = question, ids = as.character(result$evidence$id))
      if (identical(result$status, "answered"))
        history(utils::tail(c(history(), list(turn)), 2L))
    })

    output$response <- shiny::renderUI({
      if (nzchar(note())) return(tags$p(class = "review-note", note()))
      item <- response()
      if (is.null(item)) return(NULL)
      answer <- item$result
      heading <- switch(answer$status, answered = "Answer", insufficient_evidence = "Insufficient evidence",
                        reviewer_error = "Reviewer unavailable", "Review result")
      facts <- lapply(seq_len(nrow(answer$evidence)), function(i) {
        # A numeric key crosses the browser boundary. The original source ID
        # is displayed verbatim and never interpolated into JavaScript.
        fact <- answer$evidence[i, , drop = FALSE]
        id <- as.character(fact$id)
        index <- match(id, evidence$id)
        tags$li(tags$strong(fact$series), " ", fact$detail, " ",
          tags$button(type = "button", class = "review-source", title = id,
            `aria-label` = paste("Inspect source", id),
            onclick = sprintf("Shiny.setInputValue('citation', %d, {priority:'event'})", index),
            sprintf("Source %d", i)))
      })
      tags$div(class = "review-answer", tags$h3(heading), tags$p(class = "review-question", item$question),
        if (length(facts)) htmltools::tagList(
          if (identical(answer$status, "insufficient_evidence"))
            tags$p("These records provide context. The question remains unresolved."),
          tags$ul(class = "review-facts", facts),
          if (answer$scope$supplied < answer$scope$records)
            tags$p(sprintf("Question context covers %d of %d selected records.",
                           answer$scope$supplied, answer$scope$records))
        ) else tags$div(class = "review-answer-text", answer$text),
        if (length(item$previous)) tags$details(tags$summary("Earlier questions in this context"),
          tags$ul(lapply(item$previous, function(turn) tags$li(turn$question)))))
    })

    shiny::observeEvent(input$citation, {
      idx <- input$citation
      if (!is.numeric(idx) || length(idx) != 1L || !is.finite(idx) ||
          idx != floor(idx) || idx < 1L || idx > nrow(evidence)) return()
      id <- evidence$id[idx]
      if (!id %in% response()$result$evidence$id || !id %in% rows()$id) return()
      citation(id)
      shiny::updateTabsetPanel(session, "view", "Report")
    })
    shiny::observeEvent(input$show_all, citation(NULL))
    output$citation_focus <- shiny::renderUI({
      id <- citation()
      if (!is.null(id)) tags$div(class = "review-focus",
        tags$span("Showing source ", tags$code(id)),
        shiny::actionButton("show_all", "Show all selected evidence"))
    })
    output$report_table <- DT::renderDT({
      data <- rows()
      if (!is.null(citation())) data <- data[data$id == citation(), , drop = FALSE]
      display <- as.data.frame(data[c("series", "stage", "candidate", "period", "outcome", "detail", "id")])
      display$stage <- gsub("_", " ", display$stage, fixed = TRUE)
      display$candidate <- gsub("_", " ", display$candidate, fixed = TRUE)
      names(display) <- c("Series", "Stage", "Candidate", "Period", "Outcome", "Evidence", "Source ID")
      DT::datatable(display, rownames = FALSE, escape = TRUE, selection = "none", class = "compact stripe",
        options = list(pageLength = 12L, lengthChange = FALSE, order = list(),
          language = list(search = "Find evidence:", emptyTable = "Select a series to inspect its evidence.")))
    })
  }
  shiny::shinyApp(ui = ui, server = server)
}
