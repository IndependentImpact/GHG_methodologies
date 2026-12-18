# A workflow graph is a list of two tibbles. `nodes` has one row per function
# call, data set or parameter; `edges` says what feeds what. Both ways of
# obtaining a graph (from the code, from a run) return this structure, so the
# renderers do not care where it came from.

.workflow_graph <- function(nodes, edges, package, values = list()) {
  nodes <- if (length(nodes)) do.call(rbind, lapply(nodes, tibble::as_tibble)) else {
    tibble::tibble(id = character(), label = character(), kind = character(),
                   detail = character(), group = character())
  }
  edges <- if (length(edges)) unique(do.call(rbind, lapply(edges, tibble::as_tibble))) else {
    tibble::tibble(from = character(), to = character(), label = character())
  }
  # Several arguments or columns between the same two nodes are one arrow.
  if (nrow(edges)) {
    key <- paste(edges$from, edges$to, sep = "\r")
    merged <- lapply(split(seq_len(nrow(edges)), factor(key, unique(key))), function(rows) {
      labels <- unique(edges$label[rows][nzchar(edges$label[rows])])
      if (length(labels) > 4L) labels <- c(labels[1:3], sprintf("+%d more", length(labels) - 3L))
      tibble::tibble(from = edges$from[rows[1L]], to = edges$to[rows[1L]],
                     label = paste(labels, collapse = ", "))
    })
    edges <- do.call(rbind, merged)
  }
  nodes <- nodes[nodes$id %in% c(edges$from, edges$to), ]
  structure(list(nodes = nodes, edges = edges, package = package,
                 values = values[names(values) %in% nodes$id]),
            class = "cdm_workflow")
}

#' @export
print.cdm_workflow <- function(x, ...) {
  kinds <- table(factor(x$nodes$kind, c("function", "dataset", "parameter")))
  cat(sprintf(
    "<cdm_workflow> %s: %d functions, %d data sets, %d parameters, %d links\n",
    x$package, kinds[["function"]], kinds[["dataset"]], kinds[["parameter"]], nrow(x$edges)
  ))
  invisible(x)
}

.reaches <- function(edges, from, to) {
  seen <- character()
  queue <- from
  while (length(queue)) {
    current <- queue[[1L]]
    queue <- queue[-1L]
    if (current %in% seen) next
    seen <- c(seen, current)
    onward <- vapply(Filter(function(edge) edge$from == current, edges),
                     function(edge) edge$to, character(1L))
    if (to %in% onward) return(TRUE)
    queue <- c(queue, onward)
  }
  FALSE
}

.package_function_names <- function(package) {
  namespace <- asNamespace(package)
  names <- ls(namespace, all.names = TRUE)
  names[vapply(names, function(name) is.function(get(name, envir = namespace)), logical(1L))]
}

.exported_functions <- function(package) {
  intersect(getNamespaceExports(asNamespace(package)), .package_function_names(package))
}

# ---- From the code ---------------------------------------------------------

.call_name <- function(call) {
  head <- call[[1L]]
  if (is.name(head)) return(as.character(head))
  if (is.call(head) && is.name(head[[1L]]) && as.character(head[[1L]]) %in% c("::", ":::")) {
    return(as.character(head[[3L]]))
  }
  NA_character_
}

# `a %>% f(b)` is read as `f(a, b)`, which is how R already parses `a |> f(b)`.
.unpipe <- function(expr) {
  if (!is.call(expr)) return(expr)
  if (identical(.call_name(expr), "%>%") && length(expr) == 3L) {
    left <- .unpipe(expr[[2L]])
    right <- expr[[3L]]
    if (is.call(right)) {
      return(.unpipe(as.call(c(right[[1L]], left, as.list(right)[-1L]))))
    }
    return(as.call(list(right, left)))
  }
  parts <- as.list(expr)
  for (i in seq_along(parts)) {
    if (!identical(parts[[i]], quote(expr = ))) parts[i] <- list(.unpipe(parts[[i]]))
  }
  as.call(parts)
}

# A function orchestrates when its body uses the package's equation or
# aggregation functions; such a function is opened up rather than drawn.
.orchestrates <- function(fn, exported) {
  steps <- grep("^(calculate|aggregate|estimate)_", exported, value = TRUE)
  any(all.names(body(fn), functions = TRUE, unique = TRUE) %in% steps)
}

# The arguments of `do.call(f, c(list(a = x), more))`, one per named element.
.do_call_arguments <- function(args) {
  found <- list()
  collect <- function(expr) {
    if (is.call(expr) && isTRUE(.call_name(expr) %in% c("list", "c"))) {
      parts <- as.list(expr)[-1L]
      labels <- names(parts)
      if (is.null(labels)) labels <- rep("", length(parts))
      for (i in seq_along(parts)) {
        if (nzchar(labels[[i]]) && identical(.call_name(expr), "list")) {
          found[[length(found) + 1L]] <<- list(label = labels[[i]], expr = parts[[i]])
        } else {
          collect(parts[[i]])
        }
      }
    } else {
      found[[length(found) + 1L]] <<- list(label = "", expr = expr)
    }
  }
  for (arg in args) collect(arg)
  found
}

.static_walker <- function(package) {
  namespace <- asNamespace(package)
  functions <- .package_function_names(package)
  exported <- .exported_functions(package)
  state <- new.env()
  state$nodes <- list()
  state$edges <- list()
  state$unnamed <- character()
  state$indirect <- character()
  state$count <- 0L
  state$group <- NA_character_

  add_node <- function(id, label, kind, detail = "") {
    if (is.null(state$nodes[[id]])) {
      state$nodes[[id]] <- list(id = id, label = label, kind = kind, detail = detail,
                                group = state$group)
    }
    id
  }
  add_edge <- function(from, to, label = "") {
    for (origin in from) {
      state$edges[[length(state$edges) + 1L]] <- list(from = origin, to = to, label = label)
    }
  }
  lookup <- function(scope, name, columns) {
    if (exists(name, envir = scope, inherits = FALSE)) return(get(name, envir = scope))
    if (!columns) return(character())
    # A name that is neither an argument nor a local variable, passed to a
    # package function, is a column of the data in hand.
    id <- add_node(paste0("data:", name), name, "dataset", "Column of the input data")
    assign(name, id, envir = scope)
    id
  }

  walk <- function(expr, scope, target = NULL, columns = FALSE) {
    if (is.name(expr)) {
      name <- as.character(expr)
      if (!nzchar(name)) return(character())
      return(lookup(scope, name, columns))
    }
    if (!is.call(expr)) return(character())
    name <- .call_name(expr)
    args <- as.list(expr)[-1L]

    if (!is.na(name) && name %in% c("<-", "=", "<<-") && length(args) == 2L) {
      origins <- walk(args[[2L]], scope, target = if (is.name(args[[1L]])) as.character(args[[1L]]))
      if (is.name(args[[1L]])) {
        assign(as.character(args[[1L]]), origins, envir = scope)
      } else {
        # `x[[name]] <- value` adds to what x already carries.
        base <- all.vars(args[[1L]])[1L]
        if (!is.na(base)) assign(base, unique(c(lookup(scope, base, FALSE), origins)), envir = scope)
      }
      return(origins)
    }
    if (identical(name, "function")) return(character())
    if (identical(name, "{")) {
      origins <- character()
      for (i in seq_along(args)) {
        origins <- walk(args[[i]], scope, target = if (i == length(args)) target, columns = columns)
      }
      return(origins)
    }
    if (identical(name, "if")) {
      walk(args[[1L]], scope)
      branches <- lapply(args[-1L], walk, scope = scope, target = target, columns = columns)
      return(unique(unlist(branches)))
    }
    if (identical(name, "return") && length(args) == 1L) {
      return(walk(args[[1L]], scope, target = target, columns = columns))
    }
    if (identical(name, "do.call") && length(args) >= 1L) {
      what <- args[[1L]]
      callee <- if (is.character(what)) what else if (is.name(what)) as.character(what) else {
        if (is.call(what)) .call_name(what) else NA_character_
      }
      if (!is.na(callee) && callee %in% functions) {
        state$indirect <- c(state$indirect, callee)
        passed <- .do_call_arguments(args[-1L])
        return(package_call(callee, lapply(passed, function(arg) arg$expr), scope, target,
                            labels = vapply(passed, function(arg) arg$label, character(1L))))
      }
    }
    if (!is.na(name) && name %in% functions) {
      return(package_call(name, args, scope, target, labels = argument_names(name, args, expr)))
    }

    origins <- character()
    argument_names <- names(args)
    for (i in seq_along(args)) {
      if (identical(args[[i]], quote(expr = ))) next
      named <- !is.null(argument_names) && nzchar(argument_names[[i]])
      direct <- is.call(args[[i]]) && isTRUE(.call_name(args[[i]]) %in% functions)
      # `mutate(total = calculate_total(a, b))`: the argument name is the
      # name of the result, and later arguments may use it.
      found <- walk(args[[i]], scope, target = if (named && direct) argument_names[[i]],
                    columns = columns)
      if (named && direct) assign(argument_names[[i]], found, envir = scope)
      origins <- c(origins, found)
    }
    unique(origins)
  }

  argument_names <- function(name, args, call) {
    given <- names(args)
    if (is.null(given)) given <- rep("", length(args))
    matched <- tryCatch(
      names(as.list(match.call(get(name, envir = namespace), call))[-1L]),
      error = function(e) NULL
    )
    if (length(matched) == length(args)) matched else given
  }

  package_call <- function(name, args, scope, target, labels) {
    fn <- get(name, envir = namespace)
    inputs <- lapply(seq_along(args), function(i) {
      if (identical(args[[i]], quote(expr = ))) character() else walk(args[[i]], scope, columns = TRUE)
    })

    if (.orchestrates(fn, exported) && !name %in% state$stack && length(state$stack) < 6L) {
      inner <- new.env()
      for (formal in names(formals(fn))) assign(formal, character(), envir = inner)
      for (i in seq_along(args)) {
        if (nzchar(labels[[i]]) && labels[[i]] %in% names(formals(fn))) {
          assign(labels[[i]], inputs[[i]], envir = inner)
        }
      }
      outer_group <- state$group
      state$opened <- c(state$opened, name)
      state$group <- name
      state$stack <- c(state$stack, name)
      origins <- walk(body(fn), inner, target = target)
      state$stack <- utils::head(state$stack, -1L)
      state$group <- outer_group
      return(origins)
    }
    if (!name %in% exported) return(unique(unlist(inputs)))

    state$count <- state$count + 1L
    id <- add_node(sprintf("fn:%s#%d", name, state$count), name, "function")
    for (i in seq_along(args)) add_edge(inputs[[i]], id, labels[[i]])
    output <- sprintf("out:%s#%d", name, state$count)
    add_node(output, if (is.null(target)) "(unnamed result)" else target, "dataset",
             sprintf("Result of %s()", name))
    if (is.null(target)) state$unnamed <- c(state$unnamed, output)
    add_edge(id, output)
    output
  }

  list(state = state, walk = walk, add_node = add_node)
}

.estimator <- function(package) {
  namespace <- asNamespace(package)
  candidates <- sort(grep("^estimate_", .exported_functions(package), value = TRUE))
  # Of several, the estimator is the one no other estimator calls.
  called <- unlist(lapply(candidates, function(name) {
    intersect(all.names(body(get(name, envir = namespace))), setdiff(candidates, name))
  }))
  c(setdiff(candidates, called), candidates)[1L]
}

.static_analysis <- function(package) .static_analysis_of(package, .estimator(package))

.static_analysis_of <- function(package, estimator) {
  walker <- .static_walker(package)
  state <- walker$state
  if (is.na(estimator)) return(list(state = state, estimator = estimator))
  fn <- get(estimator, envir = asNamespace(package))
  scope <- new.env()
  for (formal in names(formals(fn))) {
    required <- identical(formals(fn)[[formal]], quote(expr = ))
    id <- walker$add_node(paste0("in:", formal), formal,
                          if (required) "dataset" else "parameter",
                          sprintf("Argument of %s()", estimator))
    assign(formal, id, envir = scope)
  }
  state$stack <- estimator
  state$group <- estimator
  result <- walker$walk(.unpipe(body(fn)), scope, target = "result")
  # What the estimator returns needs no name of its own.
  returned <- intersect(result, state$unnamed)
  for (id in returned) state$nodes[[id]]$label <- "result"
  state$unnamed <- setdiff(state$unnamed, returned)
  named_result <- length(result) == 1L && identical(state$nodes[[result]]$label, "result")
  if (length(result) && !length(returned) && !named_result && !all(startsWith(result, "in:"))) {
    # The estimator finishes with code of its own (a summary, a join): its
    # result comes from whatever the last steps produced.
    if (any(startsWith(result, "out:"))) result <- result[startsWith(result, "out:")]
    last <- result[!vapply(result, function(node) {
      any(vapply(setdiff(result, node), function(other) .reaches(state$edges, node, other), logical(1L)))
    }, logical(1L))]
    walker$add_node("out:result", "result", "dataset", sprintf("Result of %s()", estimator))
    for (node in last) {
      state$edges[[length(state$edges) + 1L]] <- list(from = node, to = "out:result", label = "")
    }
  }
  list(state = state, estimator = estimator)
}

#' Workflow graph of a methodology package, read from its code
#'
#' Reads the package's `estimate_*()` function and follows what it does with
#' its arguments: which package functions are called, what each result is
#' named, and which later call receives it. Functions that themselves call
#' package functions (such as `aggregate_monitoring_periods()`) are opened up,
#' so the graph shows the equation-level functions. No code is run.
#'
#' The graph is only as complete as the code is explicit. Use
#' [cdm_workflow_lint()] to see what a package hides from this reading.
#'
#' @param package Name of an installed or loaded methodology package.
#'
#' @return A `cdm_workflow` object: a list with the tibbles `nodes` (`id`,
#'   `label`, `kind`, `detail`, `group`) and `edges` (`from`, `to`, `label`).
#'   `kind` is `"function"`, `"dataset"` or `"parameter"`; `group` is the
#'   function whose body a node was found in.
#' @examples
#' \dontrun{
#' cdm_workflow_static("cdmAmsIa")
#' }
#' @seealso [cdm_workflow_trace()], [cdm_workflow_widget()], [cdm_workflow_ttl()]
#' @export
cdm_workflow_static <- function(package) {
  analysis <- .static_analysis(package)
  .workflow_graph(analysis$state$nodes, analysis$state$edges, package)
}

#' What a package's code hides from its workflow graph
#'
#' Lists the points at which [cdm_workflow_static()] cannot follow a package's
#' workflow. A package with no rows expresses its whole workflow in its
#' estimator: every equation function is reached, and every intermediate
#' result has a name.
#'
#' @param package Name of an installed or loaded methodology package.
#'
#' @return A tibble with the columns `package`, `issue` and `detail`; no rows
#'   when the workflow is fully readable.
#' @examples
#' \dontrun{
#' cdm_workflow_lint("cdmAcm0012")
#' }
#' @export
cdm_workflow_lint <- function(package) {
  analysis <- .static_analysis(package)
  state <- analysis$state
  issue <- character()
  detail <- character()
  add <- function(what, about) {
    issue <<- c(issue, rep(what, length(about)))
    detail <<- c(detail, about)
  }
  if (is.na(analysis$estimator)) {
    add("No estimator", "The package exports no estimate_*() function.")
  } else {
    reached <- unique(c(state$opened, vapply(
      Filter(function(node) node$kind == "function", state$nodes),
      function(node) node$label, character(1L)
    )))
    if (!length(reached)) {
      add("Estimator calls no package function",
          sprintf("%s() computes its result without the package's own functions.", analysis$estimator))
    }
    equations <- grep("^calculate_", .exported_functions(package), value = TRUE)
    add("Equation not reached from the estimator", sort(setdiff(equations, reached)))
    unnamed <- vapply(state$unnamed, function(id) {
      sub("^out:(.*)#[0-9]+$", "\\1", id)
    }, character(1L))
    add("Result not given a name", unname(unnamed))
    add("Called through do.call()", unique(state$indirect))
  }
  tibble::tibble(package = rep(package, length(issue)), issue = issue, detail = detail)
}

# ---- From a run ------------------------------------------------------------

.missing_argument <- structure(list(), class = "cdm_missing_argument")

.trace_recorder <- function(package) {
  namespace <- asNamespace(package)
  record <- new.env()
  record$calls <- list()
  record$events <- list()
  record$stack <- integer()

  enter <- function(name, frame) {
    fn <- get(name, envir = namespace)
    formal_names <- setdiff(names(formals(fn)), "...")
    # Arguments are read before this call goes on the stack: a package call
    # inside an argument is a step before this one, not a part of it.
    args <- lapply(formal_names, function(formal) {
      list(
        expr = eval(call("substitute", as.name(formal)), frame),
        value = tryCatch(get(formal, envir = frame, inherits = FALSE),
                         error = function(e) .missing_argument)
      )
    })
    names(args) <- formal_names
    id <- length(record$calls) + 1L
    parent <- if (length(record$stack)) record$stack[[length(record$stack)]] else NA_integer_
    record$calls[[id]] <- list(id = id, fn = name, parent = parent, args = args, value = NULL)
    record$stack <- c(record$stack, id)
    record$events[[length(record$events) + 1L]] <- list(type = "enter", id = id)
    invisible(NULL)
  }
  exit <- function(name, value) {
    id <- record$stack[[length(record$stack)]]
    record$stack <- utils::head(record$stack, -1L)
    record$calls[[id]]["value"] <- list(value)
    record$events[[length(record$events) + 1L]] <- list(type = "exit", id = id)
    invisible(NULL)
  }
  list(record = record, enter = enter, exit = exit)
}

.column_detail <- function(columns, registry) {
  if (!length(columns)) return("")
  described <- vapply(columns, function(column) {
    row <- if (is.null(registry)) integer() else which(registry$r_name == column)
    if (!length(row)) return(column)
    unit <- registry$unit_qudt[[row[[1L]]]]
    role <- registry$role[[row[[1L]]]]
    extra <- c(if (!is.na(unit) && nzchar(unit)) sub("^.*[/#:]", "", unit),
               if (!is.na(role) && nzchar(role)) sub("^.*[/#:]", "", role))
    if (length(extra)) sprintf("%s (%s)", column, paste(extra, collapse = ", ")) else column
  }, character(1L))
  paste(described, collapse = "\n")
}

.column_label <- function(columns) {
  if (!length(columns)) return("result")
  if (length(columns) <= 3L) paste(columns, collapse = "\n") else sprintf("%d columns", length(columns))
}

.expr_label <- function(expr, fallback) {
  if (is.name(expr) && nzchar(as.character(expr))) return(as.character(expr))
  text <- paste(deparse(expr, width.cutoff = 60L), collapse = " ")
  if (nchar(text) <= 40L) text else fallback
}

.trace_graph <- function(record, package) {
  calls <- record$calls
  registry <- tryCatch(cdm_variable_registry(package), error = function(e) NULL)
  namespace <- asNamespace(package)
  exported <- .exported_functions(package)
  opened <- vapply(calls, function(call) {
    .orchestrates(get(call$fn, envir = namespace), exported)
  }, logical(1L))
  # A step is a call that is not opened up; what a step calls in turn is its
  # own business and is not drawn.
  inside_step <- logical(length(calls))
  for (call in calls) {
    if (!is.na(call$parent)) {
      inside_step[[call$id]] <- inside_step[[call$parent]] || !opened[[call$parent]]
    }
  }
  nodes <- list()
  edges <- list()
  known <- list()          # what is known about each value: name, value, node
  node_columns <- list()   # columns each data node carries, for labels

  add_node <- function(id, label, kind, detail = "", group = NA_character_) {
    if (is.null(nodes[[id]])) {
      nodes[[id]] <<- list(id = id, label = label, kind = kind, detail = detail, group = group)
    }
    id
  }
  add_edge <- function(from, to, label = "") {
    edges[[length(edges) + 1L]] <<- list(from = from, to = to, label = label)
  }
  remember <- function(name, value, node) {
    known[[length(known) + 1L]] <<- list(name = name, value = value, node = node)
    if (!is.na(name)) node_columns[[node]] <<- unique(c(node_columns[[node]], name))
  }
  # Where a value came from: the same name and value, else the latest value of
  # that name, else (for a vector without a name) an identical value.
  origin <- function(name, value) {
    same_name <- if (is.na(name)) integer() else {
      which(vapply(known, function(entry) identical(entry$name, name), logical(1L)))
    }
    exact <- same_name[vapply(known[same_name], function(entry) identical(entry$value, value), logical(1L))]
    if (length(exact)) return(known[[exact[[1L]]]]$node)
    if (length(same_name)) return(known[[same_name[[length(same_name)]]]]$node)
    if (length(value) > 1L) {
      same_value <- which(vapply(known, function(entry) identical(entry$value, value), logical(1L)))
      if (length(same_value)) {
        found <- known[[same_value[[length(same_value)]]]]
        # A vector result has no name until a later call is handed it under one.
        if (is.na(found$name) && !is.na(name)) {
          known[[same_value[[length(same_value)]]]]$name <<- name
          node_columns[[found$node]] <<- unique(c(node_columns[[found$node]], name))
        }
        return(found$node)
      }
    }
    NA_character_
  }
  # A column is new when its name is, or when it holds values the column of
  # that name never held: a key column that comes back regrouped is still the
  # column that went in.
  is_new <- function(name, value) {
    same_name <- Filter(function(entry) identical(entry$name, name), known)
    !any(vapply(same_name, function(entry) all(value %in% entry$value), logical(1L)))
  }
  is_known <- function(name, value) {
    any(vapply(known, function(entry) {
      identical(entry$name, name) && identical(entry$value, value)
    }, logical(1L)))
  }
  reaches <- function(from, to) .reaches(edges, from, to)
  group_of <- function(call) if (is.na(call$parent)) NA_character_ else calls[[call$parent]]$fn
  external <- function(expr, fallback, value_names) {
    label <- .expr_label(expr, fallback)
    add_node(paste0("in:", label), label, "dataset")
  }

  for (event in record$events) {
    call <- calls[[event$id]]
    if (inside_step[[event$id]]) next
    leaf <- !opened[[event$id]]
    step <- sprintf("fn:%s#%d", call$fn, call$id)

    if (event$type == "enter") {
      if (leaf) add_node(step, call$fn, "function", group = group_of(call))
      defaults <- formals(get(call$fn, envir = namespace))
      for (argument in names(call$args)) {
        value <- call$args[[argument]]$value
        expr <- call$args[[argument]]$expr
        if (inherits(value, "cdm_missing_argument") || is.null(value)) next

        if (is.data.frame(value)) {
          sources <- vapply(names(value), function(column) origin(column, value[[column]]),
                            character(1L))
          if (anyNA(sources)) {
            node <- external(expr, argument)
            for (column in names(value)[is.na(sources)]) remember(column, value[[column]], node)
            sources[is.na(sources)] <- node
          }
          if (!leaf) next
          from <- unique(sources)
          # Key columns travel with every table; the table that matters is
          # the one a function's result was added to.
          produced <- from[startsWith(from, "out:")]
          if (length(produced)) {
            from <- produced
          } else if (length(from) > 1L) {
            # Tables share key columns; a table is the one most of it came from.
            from <- names(which.max(table(sources)[from]))
          }
          from <- from[!vapply(from, function(node) {
            any(vapply(setdiff(from, node), function(other) reaches(node, other), logical(1L)))
          }, logical(1L))]
          for (node in from) add_edge(node, step, argument)
          next
        }
        if (!leaf || !is.atomic(value)) next

        hint <- if (is.name(expr)) as.character(expr) else NA_character_
        scalar <- length(value) == 1L
        source <- if (scalar && !is_known(hint, value)) NA_character_ else origin(hint, value)
        if (!is.na(source)) {
          add_edge(source, step, if (is.na(hint)) argument else hint)
        } else if (!scalar) {
          node <- external(expr, argument)
          remember(hint, value, node)
          add_edge(node, step, argument)
        } else if (is.numeric(value)) {
          default <- tryCatch(eval(defaults[[argument]], baseenv()), error = function(e) NULL)
          if (!isTRUE(all.equal(default, value))) {
            text <- sprintf("%s = %s", argument, format(value, digits = 6L))
            add_edge(add_node(paste0("par:", text), text, "parameter"), step, argument)
          }
        }
      }
      next
    }

    value <- call$value
    if (leaf) {
      output <- sprintf("out:%s#%d", call$fn, call$id)
      if (is.data.frame(value)) {
        # What a step adds: columns its own input tables did not have, or
        # that hold values they did not hold.
        given <- Filter(is.data.frame, lapply(call$args, function(argument) argument$value))
        fresh <- names(value)[!vapply(names(value), function(column) {
          any(vapply(given, function(table) {
            column %in% names(table) && all(value[[column]] %in% table[[column]])
          }, logical(1L)))
        }, logical(1L))]
        if (length(fresh)) {
          add_node(output, "", "dataset", group = group_of(call))
          add_edge(step, output)
          for (column in fresh) remember(column, value[[column]], output)
        }
      } else if (is.atomic(value) && length(value)) {
        add_node(output, "", "dataset", group = group_of(call))
        add_edge(step, output)
        remember(NA_character_, value, output)
      }
    } else if (is.na(call$parent) && is.data.frame(value)) {
      fresh <- names(value)[vapply(names(value), function(column) is_new(column, value[[column]]), logical(1L))]
      if (length(fresh)) {
        result <- add_node(sprintf("res:%s#%d", call$fn, call$id), "", "dataset")
        from <- unique(stats::na.omit(vapply(fresh, function(column) {
          origin(column, value[[column]])
        }, character(1L))))
        from <- from[startsWith(from, "out:")]
        if (!length(from)) {
          # Nothing matches by name: the result summarises whatever the steps
          # left unused.
          made <- vapply(Filter(function(node) startsWith(node$id, "out:"), nodes),
                         function(node) node$id, character(1L))
          used <- vapply(edges, function(edge) edge$from, character(1L))
          from <- setdiff(made, used)
        }
        for (node in from) add_edge(node, result, "summarised")
        for (column in fresh) remember(column, value[[column]], result)
      }
    }
  }

  # A vector result has no name of its own; it takes the name of the column it
  # was later stored in.
  tables <- unlist(lapply(calls, function(call) {
    values <- c(lapply(call$args, function(argument) argument$value), list(call$value))
    Filter(is.data.frame, values)
  }), recursive = FALSE)
  for (entry in Filter(function(entry) is.na(entry$name), known)) {
    for (table in tables) {
      match <- names(table)[vapply(table, function(column) identical(unname(column), unname(entry$value)),
                                   logical(1L))]
      if (length(match)) {
        node_columns[[entry$node]] <- unique(c(node_columns[[entry$node]], match[[1L]]))
        break
      }
    }
  }
  for (id in names(nodes)) {
    if (nodes[[id]]$kind != "dataset") next
    columns <- node_columns[[id]]
    if (!nzchar(nodes[[id]]$label)) {
      nodes[[id]]$label <- if (length(columns)) .column_label(columns) else {
        sub("^(out|res):(calculate_|estimate_)?(.*)#[0-9]+$", "\\3", id)
      }
    }
    nodes[[id]]$detail <- .column_detail(columns, registry)
  }
  # What each data node held, for the viewer: its columns as a table where
  # they line up, else the values as they are.
  values <- list()
  for (id in names(nodes)) {
    held <- Filter(function(entry) identical(entry$node, id), known)
    if (!length(held)) next
    names(held) <- vapply(seq_along(held), function(i) {
      name <- held[[i]]$name
      if (!is.na(name)) return(name)
      columns <- node_columns[[id]]
      if (length(columns) >= i) columns[[i]] else "value"
    }, character(1L))
    held <- lapply(held[!duplicated(names(held), fromLast = TRUE)], function(entry) entry$value)
    atomic <- vapply(held, is.atomic, logical(1L))
    values[[id]] <- if (all(atomic) && length(unique(lengths(held))) == 1L) {
      tibble::as_tibble(held, .name_repair = "minimal")
    } else if (length(held) == 1L) held[[1L]] else held
  }
  .workflow_graph(nodes, edges, package, values)
}

#' Workflow graph of a methodology package, recorded from a run
#'
#' Evaluates `expr` while recording every call to an exported function of
#' `package`: the data each call receives and the columns its result adds. A
#' call is linked to an earlier one when it receives a column that the earlier
#' call produced, so the graph shows the flow that actually took place,
#' however the package's code is written.
#'
#' Functions that call other package functions are not drawn themselves; their
#' name is the `group` of the steps inside them.
#'
#' @param expr Code to run, typically a simulation followed by the estimator.
#' @param package Name of the methodology package whose functions to record.
#'
#' @return A `cdm_workflow` object, as [cdm_workflow_static()] returns. Data
#'   nodes carry their columns in `detail`, with unit and role from the
#'   package's variable registry.
#' @examples
#' \dontrun{
#' cdm_workflow_trace(
#'   cdmAcm0012::estimate_emission_reductions_acm0012(cdmAcm0012::simulate_acm0012_dataset()),
#'   "cdmAcm0012"
#' )
#' }
#' @seealso [cdm_workflow_static()], [cdm_workflow_widget()], [cdm_workflow_ttl()]
#' @export
cdm_workflow_trace <- function(expr, package) {
  expr <- substitute(expr)
  envir <- parent.frame()
  namespace <- asNamespace(package)
  recorder <- .trace_recorder(package)
  traced <- .exported_functions(package)
  on.exit(for (name in traced) {
    suppressMessages(try(untrace(name, where = namespace), silent = TRUE))
  }, add = TRUE)
  for (name in traced) {
    suppressMessages(trace(
      name,
      tracer = bquote(.(recorder$enter)(.(name), environment())),
      exit = bquote(.(recorder$exit)(.(name), returnValue())),
      where = namespace, print = FALSE
    ))
  }
  # Reading an argument that the function itself reads differently (a bare
  # column name, say) fails quietly here and is evaluated again by the function.
  withCallingHandlers(
    eval(expr, envir),
    warning = function(w) {
      if (grepl("restarting interrupted promise evaluation", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
  .trace_graph(recorder$record, package)
}

# ---- Drawing and export ----------------------------------------------------

# ---- Viewer -----------------------------------------------------------------

.viewer_rows <- 25L

.type_label <- function(x) {
  if (is.factor(x)) "fct" else if (inherits(x, "Date")) "date" else if (inherits(x, "POSIXt")) "dttm"
  else switch(typeof(x), integer = "int", double = "dbl", character = "chr", logical = "lgl", typeof(x))
}

.unit_label <- function(column, registry) {
  row <- if (is.null(registry)) integer() else which(registry$r_name == column)
  if (!length(row)) return("")
  unit <- registry$unit_qudt[[row[[1L]]]]
  if (is.na(unit) || !nzchar(unit)) "" else sub("^.*[/#:]", "", unit)
}

.viewer_cell <- function(x) {
  if (is.numeric(x)) x <- signif(x, 5)
  text <- if (is.list(x)) vapply(x, function(item) paste(deparse(item), collapse = " "), character(1L))
          else format(x, trim = TRUE)
  .html_escape(text)
}

.viewer_table <- function(header, columns, align) {
  cell <- "padding:3px 10px;border-bottom:1px solid #ddd;white-space:nowrap;"
  head <- sprintf("<th style=\"%stext-align:%s;vertical-align:bottom;background:#f4f1e8;position:sticky;top:0\">%s</th>",
                  cell, align, header)
  body <- vapply(seq_along(columns[[1L]]), function(i) {
    cells <- vapply(seq_along(columns), function(j) columns[[j]][[i]], character(1L))
    sprintf("<tr>%s</tr>", paste(sprintf("<td style=\"%stext-align:%s\">%s</td>", cell, align, cells),
                                 collapse = ""))
  }, character(1L))
  sprintf("<table style=\"border-collapse:collapse;font-size:13px\"><thead><tr>%s</tr></thead><tbody>%s</tbody></table>",
          paste(head, collapse = ""), paste(body, collapse = ""))
}

# What a click on a node shows: a table with each column's type and unit, the
# entries of a list of arguments, or the value itself.
.viewer_html <- function(label, value, registry = NULL) {
  heading <- sprintf("<h4 style=\"margin:0 0 6px 0\">%s</h4>", .html_escape(gsub("\n", ", ", label, fixed = TRUE)))
  note <- function(text) sprintf("<p style=\"margin:0 0 8px 0;color:#555\">%s</p>", text)
  if (is.data.frame(value)) {
    shown <- utils::head(value, .viewer_rows)
    header <- vapply(names(value), function(column) {
      about <- c(.type_label(value[[column]]), .unit_label(column, registry))
      sprintf("%s<br><span style=\"font-weight:normal;color:#666\">%s</span>", .html_escape(column),
              .html_escape(paste(about[nzchar(about)], collapse = ", ")))
    }, character(1L))
    align <- ifelse(vapply(value, is.numeric, logical(1L)), "right", "left")
    size <- sprintf("A table of %d rows and %d columns%s.", nrow(value), ncol(value),
                    if (nrow(value) > nrow(shown)) sprintf("; the first %d rows are shown", nrow(shown)) else "")
    return(paste0(heading, note(size), .viewer_table(header, lapply(shown, .viewer_cell), align)))
  }
  if (is.list(value) && length(value) && !is.null(names(value))) {
    entries <- vapply(value, function(item) {
      .html_escape(paste(deparse(item, width.cutoff = 80L), collapse = " "))
    }, character(1L))
    return(paste0(heading, note(sprintf("A list of %d named value%s.", length(value), if (length(value) == 1L) "" else "s")),
                  .viewer_table(c("name", "value"), list(.html_escape(names(value)), entries), "left")))
  }
  if (is.atomic(value) && length(value) > 1L) {
    shown <- utils::head(value, .viewer_rows)
    about <- sprintf("%d values (%s)%s.", length(value), .type_label(value),
                     if (length(value) > length(shown)) sprintf("; the first %d are shown", length(shown)) else "")
    return(paste0(heading, note(about), .viewer_table("value", list(.viewer_cell(shown)), "left")))
  }
  text <- if (is.atomic(value)) format(value, digits = 6L) else paste(deparse(value), collapse = "\n")
  paste0(heading, sprintf("<pre style=\"margin:0\">%s</pre>", .html_escape(text)))
}

.viewer_click <- "function(params) {
  if (!params.nodes.length) return;
  var node = this.body.data.nodes.get(params.nodes[0]);
  if (!node || !node.viewer) return;
  var old = document.getElementById('cdm-workflow-viewer');
  if (old) old.remove();
  var back = document.createElement('div');
  back.id = 'cdm-workflow-viewer';
  back.style.cssText = 'position:fixed;top:0;left:0;right:0;bottom:0;background:rgba(0,0,0,0.45);z-index:10000;display:flex;align-items:center;justify-content:center;';
  var box = document.createElement('div');
  box.setAttribute('role', 'dialog');
  box.style.cssText = 'background:#fff;color:#222;max-width:90vw;max-height:85vh;overflow:auto;padding:16px 20px;border-radius:6px;box-shadow:0 8px 30px rgba(0,0,0,0.3);font-size:14px;text-align:left;';
  box.innerHTML = '<button type=\"button\" aria-label=\"Close\" style=\"float:right;border:0;background:none;font-size:22px;line-height:1;cursor:pointer;margin-left:16px\">&times;</button>' + node.viewer;
  back.appendChild(box);
  document.body.appendChild(back);
  var key = function(e) { if (e.key === 'Escape') close(); };
  var close = function() { back.remove(); document.removeEventListener('keydown', key); };
  document.addEventListener('keydown', key);
  back.addEventListener('click', function(e) { if (e.target === back) close(); });
  box.querySelector('button').addEventListener('click', close);
}"

#' Draw a workflow graph as a layered network
#'
#' Draws a workflow graph from left to right: data sets as boxes, functions
#' as ellipses, parameters as plain text. Hovering over a node shows its
#' columns or its purpose.
#'
#' Clicking a node opens a viewer. For a function it shows the purpose and
#' signature. For data it shows the table itself, each column headed by its
#' type and its unit from the package's variable registry, or the entries of a
#' list of arguments. A recorded graph knows what every data node held; a
#' graph read from the code holds no data, so name the values to show in
#' `data` and give a recorded graph as `run` for the results. An argument of
#' the estimator that is not in `data` shows its default.
#'
#' @param graph A `cdm_workflow` object from [cdm_workflow_static()] or
#'   [cdm_workflow_trace()].
#' @param data A named list of values to show when a data or parameter node of
#'   that name is clicked, typically the arguments the estimator is called
#'   with. Takes precedence over what a recorded graph holds.
#' @param run A recorded graph of the same package, from
#'   [cdm_workflow_trace()]. In a graph read from the code, the result of each
#'   function then shows the columns that function added in the run.
#' @param height,width Size of the widget. With `height = NULL` the height
#'   grows with the number of nodes, between 420 and 800 pixels.
#'
#' @return A `visNetwork` HTML widget.
#' @examples
#' \dontrun{
#' cdm_workflow_widget(cdm_workflow_static("cdmAmsIa"))
#' }
#' @export
cdm_workflow_widget <- function(graph, data = NULL, run = NULL, height = NULL, width = "100%") {
  if (is.null(height)) {
    height <- sprintf("%dpx", min(max(420L, 300L + 14L * nrow(graph$nodes)), 800L))
  }
  if (!requireNamespace("visNetwork", quietly = TRUE)) {
    stop("Package 'visNetwork' is needed to draw a workflow graph.", call. = FALSE)
  }
  nodes <- graph$nodes
  reference <- tryCatch(cdm_function_reference(graph$package, html = FALSE),
                        error = function(e) NULL)
  purpose <- function(name) {
    row <- if (is.null(reference)) integer() else which(reference$Function == name)
    if (length(row)) reference$Purpose[[row[[1L]]]] else ""
  }
  title <- vapply(seq_len(nrow(nodes)), function(i) {
    text <- if (nodes$kind[[i]] == "function") purpose(nodes$label[[i]]) else nodes$detail[[i]]
    within <- if (!is.na(nodes$group[[i]])) sprintf("In %s()", nodes$group[[i]]) else NULL
    paste(.html_escape(c(nodes$label[[i]], text[nzchar(text)], within)), collapse = "<br>")
  }, character(1L))
  title <- gsub("\n", "<br>", title, fixed = TRUE)
  registry <- tryCatch(cdm_variable_registry(graph$package), error = function(e) NULL)
  # What a run produced, for the results of the same functions in a graph
  # read from the code: the n-th call of a function in the code is the n-th
  # call of it in the run, where both have as many. The run's overall result
  # is the result of the graph.
  nth_call <- function(ids) {
    step <- sub("^out:(.*)#[0-9]+$", "\\1", ids)
    order <- as.integer(sub("^.*#", "", ids))
    nth <- stats::ave(order, step, FUN = rank)
    count <- stats::ave(order, step, FUN = length)
    stats::setNames(sprintf("%s|%d|%d", step, nth, count), ids)
  }
  step_of <- function(id) {
    made <- grep("^out:.*#[0-9]+$", nodes$id, value = TRUE)
    if (id %in% made) nth_call(made)[[id]] else if (identical(id, "out:result")) "result" else ""
  }
  produced <- list()
  if (!is.null(run)) {
    made <- grep("^out:.*#[0-9]+$", names(run$values), value = TRUE)
    if (length(made)) produced <- stats::setNames(run$values[made], nth_call(made))
    overall <- grep("^res:", names(run$values), value = TRUE)
    if (length(overall) == 1L) produced$result <- run$values[[overall]]
  }
  defaults <- tryCatch(as.list(formals(get(.estimator(graph$package), envir = asNamespace(graph$package)))),
                       error = function(e) list())
  viewer <- vapply(seq_len(nrow(nodes)), function(i) {
    id <- nodes$id[[i]]
    label <- nodes$label[[i]]
    if (nodes$kind[[i]] == "function") {
      row <- if (is.null(reference)) integer() else which(reference$Function == label)
      if (!length(row)) return("")
      return(sprintf("<h4 style=\"margin:0 0 6px 0\">%s()</h4><p style=\"margin:0 0 8px 0\">%s</p><pre style=\"margin:0;white-space:pre-wrap\">%s</pre>",
                     .html_escape(label), .html_escape(reference$Purpose[[row[[1L]]]]),
                     .html_escape(reference$Signature[[row[[1L]]]])))
    }
    value <- if (label %in% names(data)) data[[label]] else graph$values[[id]]
    if (is.null(value)) value <- produced[[step_of(id)]]
    if (is.null(value) && startsWith(id, "data:")) {
      # A column of the input data: shown from the table that has it.
      holder <- Filter(function(table) is.data.frame(table) && label %in% names(table), data)
      if (length(holder)) value <- holder[[1L]][label]
    }
    if (!is.null(value)) return(.viewer_html(label, value, registry))
    if (!startsWith(id, "in:") || !label %in% names(defaults) ||
        identical(defaults[[label]], quote(expr = ))) {
      return("")
    }
    sprintf("%s<p style=\"margin:0\">Not given here; the default is <code>%s</code>.</p>",
            sprintf("<h4 style=\"margin:0 0 6px 0\">%s</h4>", .html_escape(label)),
            .html_escape(paste(deparse(defaults[[label]]), collapse = " ")))
  }, character(1L))
  title <- ifelse(nzchar(viewer), paste0(title, "<br><i>Click to view</i>"), title)
  style <- list(
    `function` = list(shape = "ellipse", background = "#DCEBFA", border = "#2B6CB0"),
    dataset = list(shape = "box", background = "#F4F1E8", border = "#8A7F5C"),
    parameter = list(shape = "text", background = "#FFFFFF", border = "#FFFFFF")
  )
  # A long name is broken at the underscore nearest its middle.
  wrap <- function(label) {
    if (nchar(label) <= 30L || grepl("\n", label, fixed = TRUE)) return(label)
    breaks <- gregexpr("_", label, fixed = TRUE)[[1L]]
    if (breaks[[1L]] < 0L) return(label)
    at <- breaks[[which.min(abs(breaks - nchar(label) / 2))]]
    paste0(substr(label, 1L, at), "\n", substr(label, at + 1L, nchar(label)))
  }
  labels <- stats::setNames(nodes$label, nodes$id)
  # An arrow is labelled with the argument it feeds only where that says more
  # than the name of the data it starts from.
  edge_label <- ifelse(
    graph$edges$label == labels[graph$edges$from] | graph$edges$label == "summarised" |
      nchar(graph$edges$label) > 24L,
    "", graph$edges$label
  )
  vis_nodes <- data.frame(
    id = nodes$id, label = vapply(nodes$label, wrap, character(1L)), title = title,
    shape = vapply(nodes$kind, function(kind) style[[kind]]$shape, character(1L)),
    color.background = vapply(nodes$kind, function(kind) style[[kind]]$background, character(1L)),
    color.border = vapply(nodes$kind, function(kind) style[[kind]]$border, character(1L)),
    viewer = viewer, stringsAsFactors = FALSE
  )
  vis_edges <- data.frame(from = graph$edges$from, to = graph$edges$to,
                          label = unname(edge_label), title = graph$edges$label,
                          arrows = "to", stringsAsFactors = FALSE)
  network <- visNetwork::visNetwork(vis_nodes, vis_edges, height = height, width = width)
  network <- visNetwork::visNodes(network, font = list(size = 14))
  network <- visNetwork::visEdges(network, font = list(size = 10, align = "middle"),
                                  color = list(color = "#8C8C8C"), smooth = list(type = "cubicBezier"))
  network <- visNetwork::visHierarchicalLayout(network, direction = "LR", sortMethod = "directed",
                                               levelSeparation = 300, nodeSpacing = 80)
  network <- visNetwork::visPhysics(network, enabled = FALSE)
  network <- visNetwork::visInteraction(network, dragNodes = TRUE, zoomView = TRUE, hover = TRUE)
  visNetwork::visEvents(network, click = .viewer_click)
}

.methodology_iri <- function(package) {
  sprintf("http://independentimpact.org/methodology/%s/", sub("^cdm", "", package))
}

.ttl_string <- function(text) {
  text <- gsub("\\", "\\\\", text, fixed = TRUE)
  text <- gsub("\"", "\\\"", text, fixed = TRUE)
  paste0("\"", gsub("\n", "\\n", text, fixed = TRUE), "\"")
}

#' Export a workflow graph as Turtle
#'
#' Writes a workflow graph with the P-Plan vocabulary, an extension of PROV-O
#' for plans: the workflow is a `p-plan:Plan`, each function call a
#' `p-plan:Step`, and each data set or parameter a `p-plan:Variable` that is
#' the input of the steps that receive it and the output of the step that
#' produces it.
#'
#' @param graph A `cdm_workflow` object from [cdm_workflow_static()] or
#'   [cdm_workflow_trace()].
#' @param file Path to write to. If `NULL`, nothing is written.
#' @param plan Whether to state the plan and that every step and variable
#'   belongs to it. `FALSE` leaves only the links between steps and
#'   variables, which is what a graph drawing needs: the plan would otherwise
#'   sit in the middle with a link to every node.
#'
#' @return The Turtle document as a character vector of lines, invisibly when
#'   written to `file`.
#' @examples
#' \dontrun{
#' cat(cdm_workflow_ttl(cdm_workflow_static("cdmAmsIa")), sep = "\n")
#' }
#' @export
cdm_workflow_ttl <- function(graph, file = NULL, plan = TRUE) {
  base <- paste0(.methodology_iri(graph$package), "workflow")
  nodes <- graph$nodes
  local <- make.unique(gsub("[^A-Za-z0-9]+", "-", sub("^[a-z]+:", "", nodes$id)), sep = "-")
  local <- gsub("^-+|-+$", "", local)
  iri <- sprintf("<%s/%s/%s>", base, ifelse(nodes$kind == "function", "step", "variable"), local)
  names(iri) <- nodes$id
  plan_iri <- sprintf("<%s>", base)

  lines <- c(
    "@prefix p-plan: <http://purl.org/net/p-plan#> .",
    "@prefix prov: <http://www.w3.org/ns/prov#> .",
    "@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .",
    if (plan) c(
      "",
      sprintf("%s a p-plan:Plan, prov:Plan ;", plan_iri),
      sprintf("    rdfs:label %s .", .ttl_string(sprintf("Workflow of %s", graph$package)))
    )
  )
  for (i in seq_len(nrow(nodes))) {
    id <- nodes$id[[i]]
    is_step <- nodes$kind[[i]] == "function"
    statements <- c(
      sprintf("a %s", if (is_step) "p-plan:Step" else "p-plan:Variable"),
      sprintf("rdfs:label %s", .ttl_string(gsub("\n", ", ", nodes$label[[i]], fixed = TRUE))),
      if (nzchar(nodes$detail[[i]])) sprintf("rdfs:comment %s", .ttl_string(nodes$detail[[i]])),
      if (plan) sprintf("%s %s", if (is_step) "p-plan:isStepOfPlan" else "p-plan:isVariableOfPlan", plan_iri)
    )
    if (is_step) {
      inputs <- graph$edges$from[graph$edges$to == id]
      if (length(inputs)) {
        statements <- c(statements, sprintf("p-plan:hasInputVar %s", paste(iri[inputs], collapse = ", ")))
      }
    } else {
      makers <- graph$edges$from[graph$edges$to == id]
      steps <- makers[makers %in% nodes$id[nodes$kind == "function"]]
      sources <- setdiff(makers, steps)
      if (length(steps)) {
        statements <- c(statements, sprintf("p-plan:isOutputVarOf %s", paste(iri[steps], collapse = ", ")))
      }
      if (length(sources)) {
        statements <- c(statements, sprintf("prov:wasDerivedFrom %s", paste(iri[sources], collapse = ", ")))
      }
    }
    lines <- c(lines, "", sprintf("%s %s .", iri[[id]], paste(statements, collapse = " ;\n    ")))
  }
  if (is.null(file)) return(lines)
  writeLines(lines, file)
  invisible(lines)
}
