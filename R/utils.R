#' Retrieve datasources if not specified
#'
#' @param datasources An optional list of data sources. If not provided, the function will attempt
#' to find available data sources.
#' @importFrom DSI datashield.connections_find
#' @return A list of data sources.
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.getDatasources <- function(datasources) {
  if (is.null(datasources)) {
    datasources <- datashield.connections_find()
  }
  return(datasources)
}

#' Verify that the provided data sources are of class 'DSConnection'.
#'
#' @param datasources A list of data sources.
#' @param call The frame to report the error from.
#' @importFrom cli cli_abort
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.verifyDatasources <- function(datasources, call = parent.frame()) {
  isConnectionClass <- vapply(datasources, function(x) inherits(unlist(x), "DSConnection"), logical(1))
  if (!all(isConnectionClass)) {
    bad <- which(!isConnectionClass)
    supplied <- vapply(datasources[bad], .describeSupplied, character(1)) # nolint: object_usage_linter. Used in the cli template
    bullets <- stats::setNames(paste0("Element ", bad, " is {supplied[", seq_along(bad), "]}."), rep("x", length(bad)))
    cli_abort(c("{.arg datasources} must be a list of {.cls DSConnection} objects.", bullets), call = call)
  }
}

#' Set and verify data sources.
#'
#' @param datasources An optional list of data sources. If not provided, the function will attempt
#' to find available data sources.
#' @param call The frame to report the error from.
#' @return A list of verified data sources.
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.resolveDatasources <- function(datasources, call = parent.frame()) {
  datasources <- .getDatasources(datasources)
  .verifyDatasources(datasources, call = call)
  return(datasources)
}

#' Check cross-study class consistency from a list of server aggregate results
#'
#' Batch-refactored server functions return a list per study that includes one
#' or more class fields. This helper verifies that the chosen field is identical
#' across all studies and aborts if not.
#'
#' @param results A named list of server-side aggregate results, one per study,
#'   each containing the class field named by `field`.
#' @param field The name of the element holding the class. Default `"class"`.
#' @param objectName Optional name of the input object, used to make the error
#'   message specific. If `NULL` a generic message is used.
#' @param call The frame to report the error from.
#' @importFrom cli cli_abort
#' @return Invisibly returns `NULL`. Called for its side effect (error checking).
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.checkClassConsistency <- function(results, field = "class", objectName = NULL, call = parent.frame()) {
  classes <- lapply(results, function(r) r[[field]])
  if (length(unique(lapply(classes, sort))) > 1) {
    if (is.null(objectName)) {
      cli_abort(c("The input object must have the same class in all studies.", .describeStudyClasses(classes)), call = call)
    }
    cli_abort(c("{.val {objectName}} must have the same class in all studies.", .describeStudyClasses(classes)), call = call)
  }
}

#' Describe the Class of an Object in Each Study
#'
#' @param classes A named list with the class of the object in each study.
#' @return A character vector of `cli` bullets, one per study, named `"x"`.
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.describeStudyClasses <- function(classes) {
  described <- vapply(classes, function(cls) cli::format_inline("{.cls {cls}}"), character(1))
  studies <- vapply(names(classes), function(study) cli::format_inline("{.val {study}}"), character(1))
  bullets <- paste0(studies, " has class ", described, ".")
  names(bullets) <- rep("x", length(bullets))
  bullets
}

#' Check That a New Object Name Is Valid
#'
#' Internal helper that checks whether the name supplied for a server-side
#' output object is a single character string. If not, it aborts with a
#' user-friendly error.
#'
#' @param newobj A character string naming the object to be created server-side.
#' @param call The frame to report the error from.
#' @importFrom cli cli_abort
#' @return Invisibly returns `NULL`. Called for its side effect (error checking).
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.checkNewobjName <- function(newobj, call = parent.frame()) {
  if (!is.character(newobj) || length(newobj) != 1) {
    supplied <- .describeSupplied(newobj) # nolint: object_usage_linter. Used in the cli template
    cli_abort("{.arg newobj} must be a single character string, not {supplied}.", call = call)
  }
}

#' Set and verify the name of a server-side output object.
#'
#' Applies the function's default name when `newobj` is `NULL`, then checks the
#' result is a single character string. The default must be applied first, since
#' `NULL` is a valid input meaning "use the default".
#'
#' @param newobj A character string naming the object to be created server-side,
#'   or `NULL` to use `default`.
#' @param default The name to use when `newobj` is `NULL`.
#' @param call The frame to report the error from.
#' @return A validated, single character string.
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.resolveNewobjName <- function(newobj, default, call = parent.frame()) {
  if (is.null(newobj)) {
    newobj <- default
  }
  .checkNewobjName(newobj, call = call)
  return(newobj)
}

#' Check That a Required Argument Is Provided
#'
#' Internal helper that aborts if a required argument is `NULL`, naming the
#' argument as it was passed by the calling function.
#'
#' @param x The argument to check.
#' @param description What the argument must be, e.g. "the name of the input vector".
#' @param call The frame to report the error from.
#' @importFrom cli cli_abort
#' @return Invisibly returns `NULL`. Called for its side effect (error checking).
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.checkArgProvided <- function(x, description, call = parent.frame()) {
  if (is.null(x)) {
    cli_abort("{.arg {deparse(substitute(x))}} must be {description}, not {.code NULL}.", call = call)
  }
}

#' Check That Required Arguments Are All Set
#'
#' @param ... The arguments to check, named as the user knows them.
#' @param call The frame to report the error from.
#' @importFrom cli cli_abort
#' @return Invisibly returns `NULL`. Called for its side effect (error checking).
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.checkArgsSet <- function(..., call = parent.frame()) {
  values <- list(...)
  unset <- names(values)[vapply(values, is.null, logical(1))]
  if (length(unset) > 0) {
    cli_abort(c(
      "{.arg {names(values)}} must all be set.",
      "x" = "{.arg {unset}} {?is/are} {.code NULL}."
    ), call = call)
  }
}

#' Convert a Seed to the Text Sent to the Server
#'
#' @param seed.as.integer A number, or `NULL` for no seed.
#' @param call The frame to report the error from.
#' @importFrom cli cli_abort
#' @return The seed as a character string, or `"NULL"` when no seed was given.
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.seedAsText <- function(seed.as.integer, call = parent.frame()) {
  if (is.null(seed.as.integer)) {
    return("NULL")
  }
  if (!is.numeric(seed.as.integer)) {
    supplied <- .describeSupplied(seed.as.integer) # nolint: object_usage_linter. Used in the cli template
    cli_abort("{.arg seed.as.integer} must be an integer or {.code NULL}, not {supplied}.", call = call)
  }
  return(as.character(seed.as.integer))
}

#' Check That a Model Formula Has No Offset or Weights Term
#'
#' The server rejects function calls inside a formula, so an `offset()` or
#' `weights()` term always fails there.
#'
#' @param formula The model formula, as a character string or formula.
#' @param call The frame to report the error from.
#' @importFrom cli cli_abort
#' @return Invisibly returns `NULL`. Called for its side effect (error checking).
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.checkOffsetInFormula <- function(formula, call = parent.frame()) {
  formulaText <- as.character(formula)
  found <- unlist(regmatches(formulaText, gregexpr("\\b(offset|weights)\\s*\\([^)]*\\)", formulaText)))
  if (length(found) > 0) {
    cli_abort(c(
      "{.arg formula} can't contain {.code offset()} or {.code weights()}.",
      "x" = "Found {.code {found}}.",
      "i" = "Use the {.arg offset} and {.arg weights} arguments instead."
    ), call = call)
  }
}

#' Check That Each Object Has a Class That Can Be Combined
#'
#' @param datasources A list of data sources.
#' @param x The names of the server-side objects.
#' @param call The frame to report the error from.
#' @importFrom cli cli_abort
#' @return Invisibly returns `NULL`. Called for its side effect (error checking).
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.checkObjectClasses <- function(datasources, x, call = parent.frame()) {
  allowed <- c("data.frame", "matrix", "numeric", "integer", "character", "factor", "logical")
  for (name in x) {
    cls <- checkClass(datasources, name, call = call)
    if (!any(allowed %in% cls)) {
      allowedClasses <- vapply(allowed, function(x) cli::format_inline("{.cls {x}}"), character(1)) # nolint: object_usage_linter. Used in the cli template
      cli_abort("{.val {name}} must be of class {.or {allowedClasses}}, not {.cls {cls}}.", call = call)
    }
  }
}

#' Check That Objects to Be Bound Together Fit in Every Study
#'
#' Warns if column names are duplicated, and aborts if the objects differ in
#' their number of rows.
#'
#' @param datasources A list of data sources.
#' @param x The names of the server-side objects.
#' @param call The frame to report the error from.
#' @importFrom cli cli_abort cli_warn
#' @return Invisibly returns `NULL`. Called for its side effect.
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.checkMultiObjectConsistency <- function(datasources, x, call = parent.frame()) {
  isTable <- vapply(x, function(name) any(checkClass(datasources, name, call = call) %in% c("data.frame", "matrix")), logical(1))
  for (j in seq_along(datasources)) {
    study <- datasources[j]
    columns <- lapply(seq_along(x), function(i) {
      if (isTable[[i]]) ds.colnames(x = x[i], datasources = study) else as.character(x[i])
    })
    if (anyDuplicated(unlist(columns)) != 0) {
      cli_warn("Some column names in {.val {names(datasources)[j]}} are duplicated, so a suffix {.val .k} is added to the kth replicate.", call = call)
    }
    rows <- vapply(seq_along(x), function(i) {
      if (isTable[[i]]) {
        return(as.numeric(ds.dim(x = x[i], type = "split", datasources = study)[[1]][1]))
      }
      as.numeric(ds.length(x[i], type = "split", datasources = study)[[1]])
    }, numeric(1))
    if (any(rows != rows[1])) {
      cli_abort(c(
        "All components must have the same number of rows.",
        "x" = "In {.val {names(datasources)[j]}}, {.val {x}} {?has/have} {rows} rows."
      ), call = call)
    }
  }
}

#' Abort Because an Argument Is Not One of the Allowed Values
#'
#' @param argName The name of the argument, as defined in the calling function.
#' @param choices A character vector of the allowed values.
#' @param call The frame to report the error from, which also holds the argument.
#' @importFrom cli cli_abort cli_inform cli_verbatim cli_warn
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.abortInvalidChoice <- function(argName, choices, call = parent.frame()) {
  supplied <- .describeSupplied(get(argName, envir = call, inherits = FALSE)) # nolint: object_usage_linter. Used in the cli template
  cli_abort("{.arg {argName}} must be {.or {.val {choices}}}, not {supplied}.", call = call)
}

#' Expand an Argument to One Value per Study
#'
#' Arguments that may differ between studies can be given either as a single
#' value, used for every study, or as a vector with one value per study.
#'
#' @param values A vector of length 1 or `numStudies`.
#' @param argName The name of the argument, used in the error message.
#' @param numStudies The number of studies being analysed.
#' @param call The frame to report the error from.
#' @importFrom cli cli_abort
#' @return A vector of length `numStudies`.
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.expandToStudies <- function(values, argName, numStudies, call = parent.frame()) {
  if (length(values) == 1) {
    return(rep(values, numStudies))
  }
  if (length(values) != numStudies) {
    supplied <- .describeSupplied(values) # nolint: object_usage_linter. Used in the cli template
    cli_abort("{.arg {argName}} must have length 1 or {numStudies} (one value per study), not {supplied}.", call = call)
  }
  return(values)
}

#' Describe a Supplied Value for an Error Message
#'
#' @param x The value the user supplied.
#' @return A string: `NULL` as code, the value if `x` is a non-empty atomic
#'   vector (quoted if character), otherwise its type, such as "a list".
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.describeSupplied <- function(x) {
  if (is.null(x)) {
    return(cli::format_inline("{.code NULL}"))
  }
  if (is.atomic(x) && length(x) > 0) {
    return(cli::format_inline("{.val {x}}"))
  }
  cli::format_inline("{.obj_type_friendly {x}}")
}

#' Mark a model result with its DataSHIELD model class
#'
#' @param x A list holding model results.
#' @param className The class of the model function that returned `x`, such as `"dsGlm"`.
#' @return `x`, with `className` and then `dsModel` placed before its existing classes.
#' @noRd
.newDsModel <- function(x, className) {
  class(x) <- c(className, "dsModel", class(x))
  x
}

#' Print a DataSHIELD model result as the plain list it is
#'
#' @param x A model result with class `dsModel`.
#' @param ... Passed to `print()`.
#' @return `x`, invisibly.
#' @noRd
#' @export
print.dsModel <- function(x, ...) {
  print(unclass(x), ...)
  invisible(x)
}

#' Pool study-level estimates by meta-analysis
#'
#' Runs `metafor::rma()` on each coefficient under maximum likelihood (ML),
#' restricted maximum likelihood (REML) and fixed effects (FE).
#'
#' @param betamatrix A matrix of coefficient estimates with one row per
#'   coefficient and one column per study.
#' @param sematrix The matching matrix of standard errors.
#' @return A list with `SLMA.pooled.ests.matrix`: a matrix with a row per
#'   coefficient and columns `pooled.ML`, `se.ML`, `pooled.REML`, `se.REML`,
#'   `pooled.FE` and `se.FE`; and `SLMA.heterogeneity`: a data frame with one
#'   row per coefficient and method, as built by `.describeRmaFit()`.
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.poolStudyEstimates <- function(betamatrix, sematrix) {
  estimators <- c("ML", "REML", "FE")
  coefficient.names <- dimnames(betamatrix)[[1]]
  pooled <- matrix(NA, nrow = nrow(betamatrix), ncol = 6)
  dimnames(pooled) <- list(coefficient.names, c("pooled.ML", "se.ML", "pooled.REML", "se.REML", "pooled.FE", "se.FE"))
  rows <- list()
  for (p in seq_len(nrow(betamatrix))) {
    for (m in seq_along(estimators)) {
      fit <- metafor::rma(yi = betamatrix[p, ], sei = sematrix[p, ], method = estimators[m])
      pooled[p, 2 * m - 1] <- fit$beta
      pooled[p, 2 * m] <- fit$se
      rows[[length(rows) + 1]] <- .describeRmaFit(fit, coefficient.names[p], estimators[m])
    }
  }
  list(SLMA.pooled.ests.matrix = pooled, SLMA.heterogeneity = do.call(rbind, rows))
}

#' Summarise one meta-analysis fit as a row of statistics
#'
#' @param fit An `rma` object from `metafor::rma()`.
#' @param coefficient The name of the pooled coefficient.
#' @param method The pooling method: `"ML"`, `"REML"` or `"FE"`.
#' @return A one-row data frame with columns `coefficient`, `method`, `k` (the
#'   number of studies pooled), `z` and `p` (test of the pooled estimate), and
#'   the heterogeneity statistics `tau2`, `I2`, `Q` and `Qp`.
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.describeRmaFit <- function(fit, coefficient, method) {
  data.frame(coefficient = coefficient, method = method, k = fit$k, z = fit$zval, p = fit$pval,
             tau2 = fit$tau2, I2 = fit$I2, Q = fit$QE, Qp = fit$QEp, stringsAsFactors = FALSE)
}

#' Describe the lme4 convergence messages of each study
#'
#' @param output.summary The per-study model summaries, in the order of `study.names`.
#' @param study.names The name of each study.
#' @return A character vector with one entry per study: the study name followed by its
#'   convergence messages joined with `"; "`, or `"no convergence error reported"`.
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @noRd
.describeConvergence <- function(output.summary, study.names) {
  vapply(seq_along(study.names), function(q) {
    messages <- output.summary[[q]]$optinfo$conv$lme4$messages
    if (is.null(messages)) {
      return(paste0(study.names[q], ": no convergence error reported"))
    }
    paste0(study.names[q], ": ", paste(messages, collapse = "; "))
  }, character(1))
}

#' Options for dsBaseClient
#'
#' @description
#' \code{options(datashield.verbose = TRUE)} prints progress messages, such as the iterations of
#' \code{ds.glm} and the steps of \code{ds.cbind}. The default is \code{FALSE}. Messages about
#' disclosure risks, invalid studies and convergence are always shown. The progress bars shown for
#' each server call are controlled separately by DSI's \code{options(datashield.progress = FALSE)}.
#' @name dsBaseClient-options
NULL

#' Report progress when \code{datashield.verbose} is set
#'
#' @param message,... Passed to \code{cli::cli_inform}.
#' @param .envir The environment the message's glue expressions are evaluated in.
#' @return Invisibly \code{NULL}. Called for its side effect.
#' @author Tim Cadman, Genomics Coordination Centre, UMCG, Netherlands
#' @importFrom cli cli_inform
#' @noRd
.inform <- function(message, ..., .envir = parent.frame()) {
  if (!isTRUE(getOption("datashield.verbose", FALSE))) {
    return(invisible(NULL))
  }
  cli_inform(message, ..., class = "datashield_verbose", .envir = .envir)
}
