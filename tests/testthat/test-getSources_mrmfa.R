edges <- data.frame(
  from = c("readA", "calcWeight", "readW", "calcFull", "readF", "calcHelper", "readH", "calcGDPLike", "readG"),
  to = c("calcTarget", "calcTarget", "calcWeight", "calcTarget", "calcFull", "calcTarget", "calcHelper",
         "readA", "calcGDPLike")
)

test_that("collectSources follows dependencies of calc functions", {
  expect_equal(collectSources("calcTarget", edges, boundaries = character(0)), c("A", "F", "H", "W"))
})

test_that("collectSources ignores dependencies of read functions", {
  expect_false("G" %in% collectSources("calcTarget", edges, boundaries = character(0)))
})

test_that("collectSources stops at boundaries except the target itself", {
  expect_equal(collectSources("calcTarget", edges, boundaries = c("calcTarget", "calcFull")), c("A", "H", "W"))
  expect_equal(collectSources("calcFull", edges, boundaries = c("calcTarget", "calcFull")), "F")
})

test_that("collectSources drops excluded and follows kept edges", {
  exclude <- list(calcTarget = "calcWeight")
  keep <- list(calcTarget = "calcFull")
  expect_equal(collectSources("calcTarget", edges, boundaries = "calcFull", exclude = exclude, keep = keep),
               c("A", "F", "H"))
})

test_that("getSourceFlags reads flags from madrat code", {
  code <- c(
    "mrmfa:::calcX" = paste(deparse(function() {
      "!# @mainsource SourceA SourceB"
      "!# @sourceexclude calcWeight"
      NULL
    }), collapse = "\n"),
    "mrmfa:::calcY" = paste(deparse(function() NULL), collapse = "\n")
  )
  graph <- data.frame(from = character(0), to = character(0))
  attr(graph, "flags") <- madrat:::getFlags(code)
  flags <- getSourceFlags(graph)
  expect_equal(flags$mainsource, list(calcX = c("SourceA", "SourceB")))
  expect_equal(flags$sourceexclude, list(calcX = "calcWeight"))
  expect_equal(flags$sourcekeep, list())
})
