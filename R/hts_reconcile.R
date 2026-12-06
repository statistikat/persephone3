# Collect observed direct SA from the engine even when the hierarchy displays
# an indirect adjustment. Forecasts are outside the reconciliation span.
hts_direct_observed <- function(node) {
  result <- node$result
  if (!identical(result$status$code, "success") || is.null(result$components$sa))
    stop("Run direct adjustments for the aggregate and every component before reconciling.",
         call. = FALSE)
  sa <- release_observed(result$components$sa, node$ts)
  if (any(!is.finite(sa))) stop("Direct adjustments must cover the observed span.", call. = FALSE)
  sa
}

hts_direct_tree <- function(node, components) {
  root <- tail(make.unique(c(names(components), "aggregate")), 1L)
  series <- setNames(list(hts_direct_observed(node)), root)
  groups <- setNames(list(names(components)), root)
  for (id in names(components)) {
    child <- components[[id]]
    if (inherits(child, "hierarchicalTimeSeries")) {
      branch <- child$directHierarchy
      if (length(branch$roots) != 1L)
        stop("A nested component must have a single root aggregate.", call. = FALSE)
      paths <- setNames(paste(id, names(branch$series), sep = "/"), names(branch$series))
      paths[branch$roots] <- id
      names(branch$series) <- unname(paths)
      series <- c(series, branch$series)
      subgroups <- lapply(branch$groups, function(ids) unname(paths[ids]))
      groups <- c(groups, setNames(subgroups, unname(paths[names(subgroups)])))
    } else {
      series <- c(series, setNames(list(hts_direct_observed(child)), id))
    }
  }
  if (anyDuplicated(names(series))) stop("Nested series paths must be unique.", call. = FALSE)
  list(series = series, groups = groups, roots = root)
}

hts_reconcile <- function(hierarchy, fixed) {
  series <- hierarchy$series
  groups <- hierarchy$groups
  ids <- names(series)
  ref <- series[[1L]]
  same_span <- function(x) stats::is.ts(x) && is.numeric(x) && !is.complex(x) && is.null(dim(x)) &&
    frequency(x) == frequency(ref) && identical(release_periods(x), release_periods(ref))
  if (!all(vapply(series, same_span, logical(1))))
    stop("Direct adjustments must have the same calendar.", call. = FALSE)
  direct <- do.call(cbind, unname(series))
  colnames(direct) <- ids
  levels <- direct
  if (is.null(fixed)) fixed <- hierarchy$roots
  published <- if (is.list(fixed)) fixed
  if (!is.null(published)) {
    fixed <- names(published)
    if (is.null(fixed) || !all(vapply(published, function(x) same_span(x) && all(is.finite(x)), logical(1))))
      stop("Published totals must be named, finite time series on the observed calendar.", call. = FALSE)
  }
  if (!is.character(fixed) || anyNA(fixed) || anyDuplicated(fixed) ||
      !all(fixed %in% names(groups)))
    stop("Fixed totals must identify distinct aggregates in this hierarchy.", call. = FALSE)
  if (!is.null(published)) levels[, fixed] <- do.call(cbind, unname(published))

  # C y = 0 encodes parent minus children. Project the free series onto these
  # constraints. SVD handles redundant totals and overlapping breakdowns.
  C <- matrix(0, length(groups), length(ids), dimnames = list(names(groups), ids))
  for (id in names(groups)) {
    C[id, id] <- 1
    C[id, groups[[id]]] <- -1
  }
  free <- setdiff(ids, fixed)
  gap <- as.matrix(levels) %*% t(C)
  decomp <- svd(C[, free, drop = FALSE])
  keep <- decomp$d > max(dim(C)) * .Machine$double.eps * max(decomp$d)
  shifts <- sweep(gap %*% decomp$u[, keep, drop = FALSE], 2L, decomp$d[keep], "/") %*%
    t(decomp$v[, keep, drop = FALSE])
  levels[, free] <- levels[, free, drop = FALSE] - shifts
  scale <- abs(as.matrix(levels)) %*% t(abs(C))
  if (any(abs(as.matrix(levels) %*% t(C)) > 100 * .Machine$double.eps *
          pmax(.Machine$double.xmin, scale) * ncol(C)))
    stop("The fixed totals are inconsistent with the sums in this hierarchy.", call. = FALSE)

  test <- function(x) {
    evidence <- auto_seasonality_tests(x)
    status <- if (any(evidence < 0.05, na.rm = TRUE)) "detected" else if (anyNA(evidence)) {
      if (auto_constant_increments(x)) "constant increments" else "unavailable"
    } else "not detected"
    data.frame(qs_p = unname(evidence["qs"]), friedman_p = unname(evidence["friedman"]),
               status = status)
  }
  diagnostics <- do.call(rbind, lapply(ids, function(id) {
    before <- test(direct[, id])
    after <- test(levels[, id])
    data.frame(series = id, fixed = id %in% fixed,
               max_abs_movement = max(abs(levels[, id] - direct[, id])),
               setNames(before, paste0("direct_", names(before))),
               setNames(after, paste0("reconciled_", names(after))))
  }))
  movement <- levels - direct
  colnames(movement) <- ids
  list(direct = direct, reconciled = levels, movement = movement, fixed = fixed,
       groups = groups, diagnostics = diagnostics)
}
