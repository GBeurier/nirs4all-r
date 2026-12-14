# The loaded Methods image supplies the catalog and parameter declarations.
.nirs4all_method_manifest <- local({
  catalog <- NULL
  function(method_id) {
    if (is.null(catalog)) {
      methods <- .nirs4all_workflow_native_call("methods-manifest",
        list(methods_library = .nirs4all_pipeline_runtime(list())))$methods
      catalog <<- stats::setNames(methods, vapply(methods, `[[`, "", "method_id"))
    }
    if (!is.character(method_id) || length(method_id) != 1L || is.na(method_id) ||
        !method_id %in% names(catalog))
      stop("Expected an exact Methods catalog ID", call. = FALSE)
    catalog[[method_id]]
  }
})

.nirs4all_method_params <- function(manifest, params) {
  .nirs4all_role_map(params, "Methods parameters")
  specs <- stats::setNames(manifest$params, vapply(manifest$params, `[[`, "", "name"))
  unknown <- setdiff(names(params), names(specs))
  if (length(unknown))
    stop("Unknown parameter for ", manifest$method_id, " (", unknown[[1L]], ")", call. = FALSE)
  for (name in names(specs)) {
    spec <- specs[[name]]
    if (!name %in% names(params)) {
      if (isTRUE(spec$required))
        stop("Missing parameter for ", manifest$method_id, " (", name, ")", call. = FALSE)
      next
    }
    value <- params[[name]]
    array <- endsWith(spec$type, "_array")
    if (array && is.list(value) && is.null(names(value)) &&
        all(lengths(value) == 1L))
      value <- unlist(value, use.names = FALSE)
    type <- sub("_array$", "", spec$type)
    valid <- is.null(dim(value)) && !anyNA(value) && (array || length(value) == 1L) &&
      switch(type,
        int = is.numeric(value) && all(is.finite(value) & value == floor(value)),
        double = is.numeric(value) && all(is.finite(value)),
        bool = is.logical(value),
        enum = is.character(value) && all(value %in% unlist(spec$choices)),
        string = is.character(value), FALSE)
    if (!valid || (!is.null(spec$min) && any(value < spec$min)) ||
        (!is.null(spec$max) && any(value > spec$max)))
      stop("Invalid parameter for ", manifest$method_id, " (", name, ")", call. = FALSE)
    params[name] <- list(value)
  }
  params
}

.nirs4all_migrate_method_id <- function(method_id, params) {
  if (identical(method_id, "preprocessing.scatter.vsn")) {
    if (identical(names(params), "eps")) return("preprocessing.scatter.correlation_weighted_snv")
    if (!"compat" %in% names(params))
      stop("VSN requires an explicit compat profile. For historical VSN specify eps or use preprocessing.scatter.correlation_weighted_snv",
           call. = FALSE)
  }
  method_id
}
