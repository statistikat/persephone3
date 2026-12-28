# Each entry describes one contest at its point in the selection loop.
# A later regression test or model reset can change the final calendar.
dashboard_calendar_scores <- function(x) {
  scores <- list()
  for (record in x$output$chain) {
    arms <- record$calendar_scores
    if (is.null(arms)) next
    winner <- which(arms$selected)
    if (length(winner) != 1L) next
    scores[[length(scores) + 1L]] <- data.frame(
      stage = record$stage,
      decision = if (grepl("atd", record$stage, fixed = TRUE)) "Trading days" else "Easter",
      candidate = arms$candidate, selected = arms$selected, aicc = arms$aicc,
      difference = arms$aicc - arms$aicc[winner], stringsAsFactors = FALSE)
  }
  external <- x$output$external_td_selection
  if (!is.null(external)) {
    # The nested test records a likelihood gain minus the additional AICc
    # penalty. This gives a score difference without an absolute AICc.
    relative <- c(0, -external$aicc_gain)
    selected <- c(!external$selected, external$selected)
    scores[[length(scores) + 1L]] <- data.frame(
      stage = "External regression", decision = "Trading days",
      candidate = c("Omit supplied block", "Retain supplied block"),
      selected = selected, aicc = NA_real_, difference = relative - relative[selected])
  }
  do.call(rbind, scores)
}

# Isolate one detection setting on a copy of the exact native request. Other
# controls remain fixed and downstream automatic model decisions can change.
dashboard_decision_refits <- function(x) {
  if (x$backend != "native" || !inherits(x$params, "persephone_native_auto_spec"))
    return(list(error = "Controlled refits require native X-13 RSA3, RSA4 or RSA5c."))
  if (x$is_stale) return(list(error = "Run the updated specification before comparing refits."))

  args <- backend_native_auto_request(x$params, x$ts)$args
  if (identical(args$control$preprocessing, FALSE)) return(list())
  if (!is.null(x$context)) {
    if (!inherits(x$context, "persephone_native_regressors"))
      return(list(error = "Controlled refits require a reproducible native regression context."))
    args$control <- NULL
    args <- c(args, native_external_arguments(x$ts, x$params, x$context, "x13"))
  }
  published <- release_observed(x$result$components$sa, x$ts)
  run <- function(request) {
    fit <- do.call(rkalos::native_x13_fit_automatic, request)
    if (!identical(fit$status, "available")) stop(fit$status, call. = FALSE)
    adjusted <- release_observed(fit$finalSA, x$ts)
    if (!all(is.finite(adjusted))) stop("Incomplete adjusted series.", call. = FALSE)
    adjusted
  }
  # The fitted record already carries the result of the baseline TD test.
  # Preserve new warnings on each scenario for display alongside its results.
  baseline <- suppressWarnings(run(args))
  if (!isTRUE(all.equal(published, baseline, tolerance = 1e-10)))
    return(list(error = "Replaying the saved settings did not reproduce the published adjustment."))

  scenarios <- list()
  # A user override takes precedence over the template. Remove the retained
  # column or fixed coefficient too, otherwise it gets added back on replay.
  control <- args$control
  if (isTRUE(control$trading_days %||% args$trading_days) || isTRUE(control$retain_trading_days) ||
      length(args[["td"]]) || length(control$fixed_td)) {
    other <- args
    other$trading_days <- FALSE
    other$td <- NULL
    if (length(control))
      other$control[c("trading_days", "retain_trading_days", "calendar_test", "stock_day",
                      "fixed_td", "fixed_lp", "trading_day_columns")] <- NULL
    scenarios[["Exclude trading days"]] <- other
  }
  if (length(args[["td"]]) && isFALSE(x$output$external_td_selection$selected)) {
    other <- args
    other$td_test <- "None"
    scenarios[["Require supplied trading days"]] <- other
  }
  if (isTRUE(control[["easter"]] %||% args$easter) || isTRUE(control$easter_duration > 0) ||
      length(control$fixed_easter)) {
    other <- args
    other$easter <- FALSE
    if (length(control))
      other$control[c("easter", "easter_duration", "easter_test_duration", "fixed_easter")] <- NULL
    scenarios[["Exclude Easter"]] <- other
  }
  detect <- if (is.null(control$outlier_types)) isTRUE(args$outliers$used) else length(control$outlier_types) > 0L
  if (detect) {
    other <- args
    other$outliers$used <- FALSE
    other$control$outlier_types <- NULL
    scenarios[["Disable outlier detection"]] <- other
  }
  lapply(scenarios, function(request) {
    tryCatch({
      notes <- character()
      adjusted <- withCallingHandlers(run(request), warning = function(w) {
        notes <<- c(notes, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
      rows <- dashboard_period_impact(x$ts, published, adjusted)
      attr(rows, "warnings") <- unique(notes)
      rows
    }, error = function(e) list(error = conditionMessage(e)))
  })
}

dashboard_period_impact <- function(series, published, adjusted, matched = NULL) {
  periods <- release_periods(series)
  freq <- stats::frequency(series)
  labels <- sprintf(if (freq == 4L) "%04d-Q%d" else "%04d-%02d", periods %/% freq, periods %% freq + 1L)
  growth <- function(level) release_growth(level, periods, 1L)
  rows <- data.frame(period = labels, published = as.numeric(published), refit = as.numeric(adjusted),
                     change = as.numeric(adjusted - published), growth_pp = growth(adjusted) - growth(published))
  if (!is.null(matched)) {
    rows$fixed_change <- as.numeric(adjusted - matched)
    rows$fixed_growth_pp <- growth(adjusted) - growth(matched)
  }
  rows
}

# Change one term in the retained model, then re-estimate its free
# coefficients with the other dated interventions and ARIMA orders fixed.
dashboard_fixed_refits <- function(x, scores) {
  previous <- x$output
  model <- previous$model
  calendar <- model$selected_calendar
  if (!identical(x$backend, "native") || is.null(calendar) || !is.null(x$context) || x$is_stale)
    return(list(error = "Individual term refits require a current stock native automatic X-13 fit with its selected calendar."))
  alternatives <- list()
  if (any(scores$decision == "Trading days")) {
    with_td <- !any(calendar$terms == "td")
    request <- backend_native_auto_request(x$params, x$ts)$args
    # The stock presets fit one working-day contrast (RSA4) or six (RSA5c),
    # and handle leap years by preadjustment on log fits or by a column otherwise.
    clustering <- request$control$td_clustering %||% request$td_clustering %||% 0L
    if (clustering %in% c(0L, 8L)) {
      other <- calendar
      other$clustering <- clustering
      leap <- with_td && (request$control$td_leap_year %||% TRUE)
      other$leap_adjust <- leap && model$log && (request$control$td_auto_adjust %||% TRUE)
      other$leap_column <- leap && !other$leap_adjust
      other$terms <- c(if (with_td) rep("td", if (clustering == 8L) 6L else 1L),
                       if (other$leap_column) "lp", if (other$easter_duration > 0L) "easter")
      alt <- model
      alt$selected_calendar <- other
      label <- if (!with_td) "Fix trading days as absent" else
        paste("Fix trading days at", if (clustering == 8L) "TD7" else "TD2")
      alternatives[[label]] <- alt
    }
  }
  easter <- if (NROW(scores)) scores[scores$decision == "Easter", , drop = FALSE]
  if (NROW(easter)) {
    last <- easter[easter$stage == utils::tail(easter$stage, 1L) & is.finite(easter$aicc), , drop = FALSE]
    duration <- as.integer(sub("^easter \\[([0-9]+)\\]$", "\\1", sub("^no Easter$", "0", last$candidate)))
    possible <- which(!is.na(duration) & duration != calendar$easter_duration)
    if (length(possible)) {
      best <- possible[which.min(last$aicc[possible])]
      alt <- model
      other <- calendar
      other$easter_duration <- duration[best]
      other$terms <- c(other$terms[other$terms != "easter"], if (duration[best] > 0L) "easter")
      alt$selected_calendar <- other
      name <- if (duration[best]) sprintf("Fix Easter at %d %s", duration[best], if (duration[best] == 1L) "day" else "days") else "Fix Easter as absent"
      alternatives[[name]] <- alt
    }
  }
  vars <- model$variables
  for (i in seq_along(vars$name)) {
    alt <- model
    alt$variables <- lapply(vars, function(values) values[-i])
    alternatives[[paste("Omit", vars$name[i])]] <- alt
  }
  if (!length(alternatives)) return(list())
  run <- function(model) {
    fit <- previous
    fit$model <- model
    result <- rkalos::native_x13_refresh(x$ts, fit)$adjusted
    if (!all(is.finite(result))) stop("Incomplete adjusted series.", call. = FALSE)
    result
  }
  matched <- run(model)
  published <- release_observed(x$result$components$sa, x$ts)
  trials <- lapply(alternatives, function(alt) tryCatch(
    dashboard_period_impact(x$ts, published, run(alt), matched),
    error = function(e) list(error = conditionMessage(e))))
  attr(trials, "baseline_offset") <- max(abs(published - matched))
  trials
}

decision_table <- function(rows) {
  tags <- htmltools::tags
  tags$table(class = "compact-table",
    tags$thead(tags$tr(lapply(names(rows), tags$th, scope = "col"))),
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
      tags$tr(lapply(rows, function(column) tags$td(as.character(column[i]))))
    })))
}

decision_number <- function(value) {
  ifelse(is.finite(value), formatC(value, digits = 5, format = "fg", flag = "#"), "Unavailable")
}

dashboard_refit_tables <- function(trials) {
  tags <- htmltools::tags
  if (!is.null(trials$error)) return(tags$p(trials$error))
  if (!length(trials)) return(tags$p("This fit has no eligible decisions to vary."))
  offset <- attr(trials, "baseline_offset")
  htmltools::tagList(
    if (!is.null(offset)) tags$p(sprintf(
      "Re-estimating the original structure changed adjusted levels by at most %s. The isolated effect compares each alternative to this matched refit.",
      trimws(decision_number(offset)))),
    lapply(names(trials), function(name) {
      rows <- trials[[name]]
      if (!is.null(rows$error)) return(tags$p(name, " \u2014 ", rows$error))
      fixed <- !is.null(rows$fixed_change)
      effect <- if (fixed) rows$fixed_change else rows$change
      largest <- which.max(abs(effect))
      summary <- if (all(effect == 0)) paste(name, "\u2014 adjusted levels unchanged") else
        sprintf("%s \u2014 largest %s %s in %s", name, if (fixed) "isolated level change" else "level change",
                trimws(decision_number(effect[largest])), rows$period[largest])
      values <- data.frame(Period = rows$period, Published = decision_number(rows$published),
        Refit = decision_number(rows$refit), "Level change" = decision_number(rows$change),
        "Growth change (pp)" = decision_number(rows$growth_pp), check.names = FALSE)
      if (fixed) {
        values[["Isolated level change"]] <- decision_number(rows$fixed_change)
        values[["Isolated growth change (pp)"]] <- decision_number(rows$fixed_growth_pp)
      }
      tags$details(tags$summary(summary), lapply(attr(rows, "warnings"), tags$p),
        tags$div(class = "decision-periods", decision_table(values)))
    }))
}

dashboard_decision_panel <- function(x, label, refits) {
  tags <- htmltools::tags
  scores <- dashboard_calendar_scores(x)
  if (is.null(scores)) {
    calendar <- tags$p("This fit has no recorded calendar candidate scores.")
  } else {
    stages <- unique(scores$stage)
    closest <- do.call(rbind, lapply(stages, function(stage) {
      rows <- scores[scores$stage == stage, , drop = FALSE]
      others <- which(!rows$selected & is.finite(rows$difference))
      if (!length(others)) return(NULL)
      competitor <- others[which.min(abs(rows$difference[others]))]
      data.frame(Stage = stage, Selected = rows$candidate[rows$selected],
        Alternative = rows$candidate[competitor], Gap = rows$difference[competitor])
    }))
    if (NROW(closest)) {
      closest <- closest[order(abs(closest$Gap)), , drop = FALSE]
      closest$Gap <- decision_number(closest$Gap)
    }
    table <- data.frame(Stage = scores$stage, Candidate = scores$candidate,
      Selected = ifelse(scores$selected, "Yes", ""), AICc = decision_number(scores$aicc),
      "AICc minus selected" = decision_number(scores$difference), check.names = FALSE)
    easter <- scores[scores$decision == "Easter", , drop = FALSE]
    easter_evidence <- NULL
    if (NROW(easter)) {
      last <- easter[easter$stage == utils::tail(easter$stage, 1L), , drop = FALSE]
      alternatives <- which(!last$selected & is.finite(last$difference))
      if (last$candidate[last$selected] == "no Easter" && length(alternatives)) {
        runner <- alternatives[which.min(abs(last$difference[alternatives]))]
        easter_evidence <- tags$p(sprintf("The last Easter selection chose no Easter. The nearest alternative, %s, scored %s AICc units above it.",
          last$candidate[runner], trimws(decision_number(last$difference[runner]))))
      } else if (identical(x$output$model$selected_calendar$easter_duration, 0L) &&
                 last$candidate[last$selected] != "no Easter") {
        easter_evidence <- tags$p(sprintf("The last Easter selection chose %s. The final model subsequently dropped that term.",
                                          last$candidate[last$selected]))
      }
    }
    calendar <- htmltools::tagList(if (NROW(closest)) decision_table(closest), easter_evidence,
      tags$details(tags$summary("All candidate scores"), decision_table(table)))
  }
  selected <- x$output$model$selected_calendar
  final <- if (!is.null(selected)) {
    terms <- c(if (any(selected$terms == "td")) sprintf("%d trading-day %s", sum(selected$terms == "td"),
        if (sum(selected$terms == "td") == 1L) "contrast" else "contrasts"),
      if (selected$leap_column) "leap-year regressor", if (selected$leap_adjust) "leap-year preadjustment",
      if (selected$easter_duration > 0) sprintf("%d-day Easter", selected$easter_duration))
    tags$p(if (length(terms)) paste0("The final stock calendar includes ", paste(terms, collapse = ", "), ".")
           else "The final fit has no stock calendar terms.")
  }
  impact <- if (refits) {
    run <- function(fn) tryCatch(fn, error = function(e) list(error = conditionMessage(e)))
    tags$div(tags$h4("Change one detection setting"),
      dashboard_refit_tables(run(dashboard_decision_refits(x))),
      tags$h4("Hold other model terms fixed"),
      dashboard_refit_tables(run(dashboard_fixed_refits(x, scores))))
  }
  tags$section(class = "card", tags$h3(class = "card-title", label),
               tags$h4("Calendar selection"), calendar, final, dashboard_outlier_evidence(x), impact)
}

dashboard_outlier_evidence <- function(x) {
  tags <- htmltools::tags
  stages <- list()
  for (record in x$output$chain) {
    detection <- record$outliers
    if (is.null(detection)) next
    decisions <- detection$decisions
    if (!length(decisions$position)) next
    dates <- outlier_period_dates(release_periods(x$ts)[decisions$position], stats::frequency(x$ts))
    stages[[length(stages) + 1L]] <- data.frame(Stage = record$stage, Date = as.character(dates),
      Outlier = decisions$type, "Detection t" = decision_number(decisions$t_statistic),
      "Critical value" = decision_number(record$scalars[["cv"]]), check.names = FALSE)
  }
  if (length(stages)) tags$details(tags$summary("Outlier detection evidence"), decision_table(do.call(rbind, stages)))
}

dashboard_outlier_changes <- function(x, y) {
  inventory <- function(obj) tryCatch({
    rows <- diagnostic_outliers(obj)
    if (is.null(rows)) stop("Missing outlier inventory.")
    data.frame(type = as.character(rows$type), date = as.character(rows$date), stringsAsFactors = FALSE)
  }, error = function(e) NULL)
  a <- inventory(x)
  b <- inventory(y)
  if (is.null(a) || is.null(b)) return(htmltools::tags$p("An outlier inventory is unavailable."))
  terms <- unique(rbind(a, b))
  if (!nrow(terms)) return(htmltools::tags$p("Neither fit has a fitted outlier."))
  key <- function(rows) paste(rows$type, rows$date)
  in_a <- key(terms) %in% key(a)
  in_b <- key(terms) %in% key(b)
  terms <- data.frame(Date = terms$date, Outlier = terms$type,
                      Fitted = ifelse(in_a & in_b, "Both series", ifelse(in_a, "Series A only", "Series B only")))
  decision_table(terms[order(terms$Date, terms$Outlier), ])
}
