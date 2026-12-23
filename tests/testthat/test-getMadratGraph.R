test_that("getMadratGraph works", {
  calcTest1 <- function() return(1)
  calcTest2 <- function() return(calcOutput("Test1"))
  globalassign("calcTest1", "calcTest2")
  expect_silent({
    graph <- getMadratGraph(packages = "madrat")
  })
  expect_setequal(graph$from_package, c("madrat", ".GlobalEnv"))
  expect_setequal(graph$to_package, c("madrat", ".GlobalEnv"))
})

test_that("MADRaT Universe detection works", {
  expect_true("madrat" %in% installedMadratUniverse())
})

test_that("tool functions referenced without calls (e.g. aggregationFunction) are tracked", {
  toolCustomAgg <- function(x, rel) {
    return(x)
  }
  calcWithAggFunc <- function(agg = toolOrderCells) {
    lapply(1, toolSplitSubtype)
    return(list(
      x = 1,
      weight = NULL,
      unit = "u",
      description = "d",
      aggregationFunction = toolCustomAgg
    ))
  }
  globalassign("toolCustomAgg", "calcWithAggFunc")

  expect_silent({
    graph <- getMadratGraph(packages = "madrat")
  })
  deps <- getDependencies("calcWithAggFunc", graph = graph)
  expect_setequal(deps$func, c("toolCustomAgg", "toolOrderCells", "toolSplitSubtype"))

  fpBefore <- fingerprint("calcWithAggFunc")
  toolCustomAgg <- function(x, rel) {
    return(x + 1)
  }
  globalassign("toolCustomAgg")
  fpAfter <- fingerprint("calcWithAggFunc")
  expect_false(identical(fpBefore, fpAfter))
})

test_that("non-function tool-prefixed tokens are ignored while missing tools warn", {
  calcSafeTokens <- function(tools = NULL) {
    toolLocal <- 1
    for (toolIter in 1:2) {
      toolLocal <- toolLocal + toolIter
    }
    x <- list(toolField = toolLocal)
    ext <- tools::file_ext("a.txt")
    # toolInComment
    msg <- "toolInString"
    return(list(x = x$toolField, ext = ext, msg = msg, agg = madrat::toolOrderCells))
  }
  globalassign("calcSafeTokens")

  expect_silent({
    graph <- getMadratGraph(packages = "madrat")
  })
  expect_identical(graph$from[graph$to == "calcSafeTokens"], "toolOrderCells")

  calcMissingAgg <- function() {
    return(list(x = 1, aggregationFunction = toolMissingCustomAgg))
  }
  globalassign("calcMissingAgg")
  expect_warning(
    graphMissing <- getMadratGraph(packages = "madrat"),
    "toolMissingCustomAgg->calcMissingAgg"
  )
  expect_identical(
    graphMissing$from_package[graphMissing$to == "calcMissingAgg" & graphMissing$from == "toolMissingCustomAgg"],
    "UNKNOWN"
  )
})
