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
              shiny::uiOutput("decision_summary"),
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
    summary_lines <- shiny::reactive(reviewSummary(rows())$lines)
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

    source_button <- function(id, number, input_name) {
      # Only a row number crosses the browser boundary. The original source ID
      # is escaped for display and never interpolated into JavaScript.
      index <- match(id, evidence$id)
      tags$button(type = "button", class = "review-source", title = id,
        `aria-label` = paste("Inspect source", id),
        onclick = sprintf("Shiny.setInputValue('%s', %d, {priority:'event'})", input_name, index),
        sprintf("Source %d", number))
    }

    render_summary <- function(lines, input_name) {
      series <- unique(lines$series)
      sources <- unique(unlist(lines$ids, use.names = FALSE))
      series_cards <- lapply(seq_along(series), function(i) {
        group <- lines[lines$series == series[i], , drop = FALSE]
        sections <- lapply(unique(group$section), function(section) {
          block <- group[group$section == section, , drop = FALSE]
          entries <- lapply(seq_len(nrow(block)), function(j) {
            ids <- unique(block$ids[[j]])
            links <- lapply(ids, function(id) source_button(id, match(id, sources), input_name))
            citations <- if (length(ids)) tags$span(class = "review-citations", links)
            if (length(ids) > 3L) citations <- tags$details(class = "review-many-citations",
              tags$summary(sprintf("%d sources", length(ids))), citations)
            tags$li(tags$span(block$text[j]), citations)
          })
          tags$div(class = "review-summary-section", tags$h4(section), tags$ul(entries))
        })
        if (length(series) > 3L) {
          tags$details(class = "review-series-card", open = if (i == 1L) "open",
            tags$summary(series[i]), sections)
        } else {
          tags$section(class = "review-series-card", tags$h3(series[i]), sections)
        }
      })
      tags$div(class = "review-summary", series_cards)
    }

    output$decision_summary <- shiny::renderUI({
      if (!is.null(citation())) return(NULL)
      lines <- summary_lines()
      tags$section(class = "review-decision-summary",
        tags$h2("Decision summary"),
        if (nrow(lines)) render_summary(lines, "summary_citation") else
          tags$p(if (length(selection())) "No summary records are available." else
            "Select a series to see its decision summary."))
    })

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
      body <- if (NROW(answer$lines)) {
        render_summary(answer$lines, "citation")
      } else if (nrow(answer$evidence)) {
        tags$ul(class = "review-facts", lapply(seq_len(nrow(answer$evidence)), function(i) {
          fact <- answer$evidence[i, , drop = FALSE]
          tags$li(tags$strong(fact$series), " ", fact$detail, " ", source_button(fact$id, i, "citation"))
        }))
      } else tags$div(class = "review-answer-text", answer$text)
      tags$div(class = "review-answer", tags$h3(heading), tags$p(class = "review-question", item$question),
        if (nrow(answer$evidence) && identical(answer$status, "insufficient_evidence"))
          tags$p("These records provide context. The question remains unresolved."),
        body,
        if (nrow(answer$evidence) && answer$scope$supplied < answer$scope$records)
          tags$p(sprintf("Question context covers %d of %d selected records.",
                         answer$scope$supplied, answer$scope$records)),
        if (length(item$previous)) tags$details(tags$summary("Earlier questions in this context"),
          tags$ul(lapply(item$previous, function(turn) tags$li(turn$question)))))
    })

    show_source <- function(idx, permitted_ids) {
      if (!is.numeric(idx) || length(idx) != 1L || !is.finite(idx) ||
          idx != floor(idx) || idx < 1L || idx > nrow(evidence)) return()
      id <- evidence$id[idx]
      if (!id %in% permitted_ids || !id %in% rows()$id) return()
      citation(id)
      shiny::updateTabsetPanel(session, "view", "Report")
    }
    shiny::observeEvent(input$summary_citation, {
      show_source(input$summary_citation, unlist(summary_lines()$ids, use.names = FALSE))
    })
    shiny::observeEvent(input$citation, {
      show_source(input$citation, response()$result$evidence$id)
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
