#' getMadratGraph
#'
#' Function returns the madrat graph of all linkages of full, calc, and read functions of the given madrat
#' based packages. Linkages to subfunctions of read functions (i.e. download, correct or convert functions)
#' are not listed separately, but collectively referred to through the corresponding read function.
#'
#' @param packages A character vector with packages for which the available Sources/Calculations should be returned
#' @param globalenv Boolean deciding whether sources/calculations in the global environment should be included or not
#' @return A data frame with 4 columns: from (source function), from_package (package the source function originates
#' from), to (function which is using the source), to_package (package of the using function)
#'
#' @author Jan Philipp Dietrich
#' @seealso \code{\link{getCalculations}}, \code{\link{getConfig}}
#' @family dependency graph
#' @importFrom stringi stri_match_all_regex
#' @export
getMadratGraph <- function(packages = installedMadratUniverse(), globalenv = getConfig("globalenv")) {
  if (is.null(getOption("MadratCache"))) {
    options(MadratCache = new.env(size = NA)) # nolint
  }

  .graphHash <- function(packages, globalenv) {
    rlibs <- .libPaths() # nolint
    # exclude renv sandbox, as modify date seems to be updated permanently,
    # causing permanent cache invalidation for the graph hash
    rlibs <- rlibs[!grepl("renv/sandbox", rlibs)]
    mtimes <- as.character(file.mtime(rlibs))
    if (globalenv) {
      f <- grep("^(read|download|convert|correct|calc|full|tool)", ls(envir = .GlobalEnv),
                perl = TRUE, value = TRUE)
      if (length(f) > 0) {
        globalenv <- sapply(mget(f, envir = .GlobalEnv), deparse) # nolint
      } else {
        globalenv <- FALSE
      }
    }
    # the "mappings" attribute of the graph is resolved by .getMappingFiles() (see getCode)
    # against the mapping configuration active at build time. Reusing a cached graph after
    # that configuration changed yields stale mapping paths, which propagate into
    # fingerprint() and therefore into the cache file names of all dependent calculations.
    mappingConfig <- c(getConfig("regionmapping"), getConfig("extramappings"), getConfig("mappingfolder"))
    return(paste0("GH", digest::digest(c(mtimes, robustSort(packages), globalenv,
                                         robustSort(mappingConfig)), algo = getConfig("hash"))))
  }

  gHash <- .graphHash(packages, globalenv)
  if (exists(gHash, envir = getOption("MadratCache"))) {
    return(get(gHash, getOption("MadratCache")))
  }

  # read in source code
  code <- getCode(packages = packages, globalenv = globalenv)

  # extract read/calc calls
  pattern <- "(readSource|calcOutput)\\( *([^=\"',]*=|) *(\"|')?([^\"',]*)[\"']?"
  matches <- stri_match_all_regex(code, pattern, omit_no_match = TRUE)
  names(matches) <- names(code)
  tmpfun <- function(x, l) {
    if (length(l[[x]]) == 0) {
      return(NULL)
    }
    out <- cbind(x, paste0(substring(l[[x]][, 2], 1, 4), l[[x]][, 5]), l[[x]])
    return(out[, c(1:4, 6:7)])
  }
  out <- lapply(names(matches), tmpfun, matches)
  out <- do.call(rbind, out)
  # clean up output
  if (is.null(out)) {
    out <- data.frame(to = character(0), from = character(0), raw = character(0),
                      class = character(0), quote = character(0), type = character(0),
                      stringsAsFactors = FALSE)
  } else {
    colnames(out) <- c("to", "from", "raw", "class", "quote", "type")
    out <- as.data.frame(out, stringsAsFactors = FALSE)
  }

  # extract tool identifiers from function ASTs (covers uncalled references like aggregationFunction = toolX)
  toolDeps <- lapply(names(code), function(callName) {
    tools <- unique(unlist(lapply(.resolveFunctionGroup(callName), .extractToolIdentifiers)))
    if (length(tools) == 0) {
      return(NULL)
    }
    return(data.frame(from = tools, to = callName, stringsAsFactors = FALSE))
  })
  out2 <- do.call(rbind, toolDeps)
  if (is.null(out2)) {
    out2 <- data.frame(from = character(0), to = character(0), stringsAsFactors = FALSE)
  }


  # set from info to NA for cases in which call statement could not be read properly
  out$from[is.na(out$quote)] <- NA
  out   <- unique(rbind(out[, c("from", "to")], out2[, c("from", "to")]))
  fpool <- attr(code, "fpool")
  out$from_package <- as.character(fpool$package[match(out$from, fpool$fname)]) # nolint
  out$to_package <- sub(":::.*$", "", out$to) # nolint
  out$to_package[!grepl(":::", out$to)] <- ".GlobalEnv"
  out$to <- sub("^.*:::", "", out$to)

  fromNA <- is.na(out$from)
  if (any(fromNA)) {
    out$from[is.na(out$from)] <- "UNKNOWN"
    out$from_package[fromNA]  <- "UNKNOWN"
    warning("Following functions contain read or calc statements which could not be identified: \n   ",
            paste(out$to[fromNA], collapse = ", "), "\n  Please adress the type explicitly in the call to allow",
            " for proper detection, e.g. readSource(\"MySource\")")
  }

  from_packageNA <- is.na(out$from_package) & !fromNA # nolint
  if (any(from_packageNA)) {
    out$from_package[from_packageNA] <- "UNKNOWN"
    warning("Following functions could not be found in the scope of packages to be checked.: \n   ",
            paste0(out$from[from_packageNA], "->", out$to[from_packageNA], collapse = ", "),
            "\n  Please make sure that they exist and adjust the scope of packages accordingly!")
  }
  # check for bidirectional package connections
  checkBidirectional(out, details = FALSE)

  for (a in c("fpool", "hash", "mappings", "flags")) {
    attr(out, a) <- attr(code, a)
  }
  assign(gHash, out, envir = getOption("MadratCache"))
  return(out)
}

.resolveFunction <- function(callName) {
  if (grepl(":::", callName, fixed = TRUE)) {
    parts <- strsplit(callName, ":::", fixed = TRUE)[[1]]
    return(get(parts[2], envir = asNamespace(parts[1]), inherits = FALSE))
  }
  return(get(callName, envir = .GlobalEnv, inherits = FALSE))
}

.resolveFunctionGroup <- function(callName) {
  fns <- list(.resolveFunction(callName))
  pattern <- "(^|::)read"
  if (grepl(pattern, callName)) {
    for (extra in c("download", "convert", "correct")) {
      fnExtra <- try(.resolveFunction(sub(pattern, paste0("\\1", extra), callName)), silent = TRUE)
      if (!inherits(fnExtra, "try-error")) {
        fns <- c(fns, list(fnExtra))
      }
    }
  }
  return(fns)
}

.walkChildren <- function(expr, fn) {
  res <- unlist(lapply(seq_along(expr), function(i) {
    el <- expr[[i]]
    if (missing(el)) {
      return(character(0))
    }
    return(fn(el))
  }))
  if (is.null(res)) {
    return(character(0))
  }
  return(res)
}

.collectLocals <- function(expr) {
  if (missing(expr) || is.null(expr)) {
    return(character(0))
  }
  locals <- character(0)
  if (is.call(expr) && is.symbol(expr[[1]])) {
    opName <- as.character(expr[[1]])
    if (opName == "function") {
      return(character(0))
    }
    if (opName %in% c("<-", "=", "for") && length(expr) >= 2 && is.symbol(expr[[2]])) {
      locals <- as.character(expr[[2]])
    }
  }
  if (is.call(expr) || is.pairlist(expr) || is.expression(expr)) {
    return(unique(c(locals, .walkChildren(expr, .collectLocals))))
  }
  return(locals)
}

.walkCall <- function(expr, bound) {
  if (is.symbol(expr[[1]])) {
    opName <- as.character(expr[[1]])
    if (opName %in% c("::", ":::")) {
      if (length(expr) >= 3 && is.symbol(expr[[3]])) {
        return(as.character(expr[[3]]))
      }
      return(character(0))
    }
    if (opName %in% c("$", "@")) {
      if (length(expr) < 2) {
        return(character(0))
      }
      el <- expr[[2]]
      if (missing(el)) {
        return(character(0))
      }
      return(.walkSymbols(el, bound))
    }
    if (opName == "function") {
      fnFormals <- if (length(expr) >= 2 && is.pairlist(expr[[2]])) expr[[2]] else NULL
      fnBody <- if (length(expr) >= 3) expr[[3]] else NULL
      newBound <- unique(c(bound, names(fnFormals), .collectLocals(fnBody)))
      return(c(.walkSymbols(fnFormals, newBound), .walkSymbols(fnBody, newBound)))
    }
  }
  return(.walkChildren(expr, function(el) .walkSymbols(el, bound)))
}

.walkSymbols <- function(expr, bound) {
  if (missing(expr) || is.null(expr)) {
    return(character(0))
  }
  if (is.symbol(expr)) {
    nm <- as.character(expr)
    if (!(nm %in% bound) && nzchar(nm)) {
      return(nm)
    }
    return(character(0))
  }
  if (is.call(expr)) {
    return(.walkCall(expr, bound))
  }
  if (is.pairlist(expr) || is.expression(expr)) {
    return(.walkChildren(expr, function(el) .walkSymbols(el, bound)))
  }
  return(character(0))
}

.extractToolIdentifiers <- function(fn) {
  if (!is.function(fn)) {
    return(character(0))
  }
  fnFormals <- formals(fn)
  fnBody <- body(fn)
  bound <- unique(c(names(fnFormals), .collectLocals(fnBody)))
  syms <- c(.walkSymbols(fnFormals, bound), .walkSymbols(fnBody, bound))
  return(unique(grep("^tool", syms, value = TRUE)))
}
