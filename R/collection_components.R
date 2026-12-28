# In the ... form, series and specification options share a namespace.
# A series named "forecast", "arima" or "td.sales" is still a series.
collection_spec_indices <- function(inputs) {
  blocks <- c(names(specfun_list), "seats", "user")
  controls <- c(p3_spec_names, "forecast", "backcast", "sigma_policy",
                "seasonal", "trend_length", "mode", "log", "variables",
                "lower_sigma", "upper_sigma")
  keys <- names(inputs)
  option <- keys %in% controls | sub("\\..*$", "", keys) %in% blocks & grepl(".", keys, fixed = TRUE)
  series <- vapply(inputs, function(x) stats::is.ts(x) || is.persephone(x), logical(1))
  which(option & !series)
}

# Constructor defaults belong to raw input series. Clone existing objects
# without replacing their backend, model or dated regression context.
collection_components <- function(inputs, method, template, backend, spec, context,
                                  targets = names(inputs)) {
  construct <- if (method == "x13") perX13 else perTramo
  selected <- names(inputs) %in% targets
  nodes <- lapply(seq_along(inputs), function(i) {
    x <- inputs[[i]]
    if (!selected[i] || is.persephone(x) || !stats::is.ts(x)) {
      return(as.persephone(x, backend = backend))
    }
    construct(x, template = template, backend = backend, spec = spec, context = context)
  })
  names(nodes) <- names(inputs)
  nodes
}
