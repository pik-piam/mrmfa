# synthetic 5-year data: identical history up to 2025, scenario-specific values after
makeGridData <- function() {
  years <- seq(1990, 2060, 5)
  x <- magclass::new.magpie(
    cells_and_regions = c("DEU", "FRA"),
    years = years,
    names = c("SSP1", "SSP2"),
    fill = 0,
    sets = c("region", "year", "scenario")
  )
  growthRates <- c(SSP1 = 0.5, SSP2 = 2)
  for (r in c("DEU", "FRA")) {
    for (s in c("SSP1", "SSP2")) {
      x[r, , s] <- 10 + 0.2 * (years - 1990) + growthRates[[s]] * pmax(0, years - 2025)
    }
  }
  x
}

test_that("toolLastCommonYear detects the last shared year", {
  x <- makeGridData()
  expect_equal(toolLastCommonYear(x), 2025)
  expect_equal(toolLastCommonYear(x[, , "SSP1"]), 2060)
  x[, 1990, "SSP1"] <- 0
  expect_null(toolLastCommonYear(x))
})

test_that("toolLastCommonYear treats values missing in all scenarios as identical", {
  x <- makeGridData()
  x[, 1990, ] <- NA
  expect_equal(toolLastCommonYear(x), 2025)
  x[, 1995, "SSP1"] <- NA
  expect_equal(toolLastCommonYear(x), 1990)
})

test_that("harmonized interpolation keeps history identical and passes through all data", {
  x <- makeGridData()
  gridYears <- magclass::getYears(x, as.integer = TRUE)
  lastHistYear <- toolLastCommonYear(x)
  interpolated <- toolInterpolate(x, years = 1990:2060, type = "monotone")
  res <- toolHarmonizeHistory(interpolated, lastHistYear = lastHistYear, refScenario = "SSP2",
                              fadeLength = diff(gridYears)[gridYears == lastHistYear])

  # without harmonization, the interpolation spreads scenario differences into the history
  expect_false(isTRUE(all.equal(as.vector(interpolated[, 1990:2025, "SSP1"]),
                                as.vector(interpolated[, 1990:2025, "SSP2"]))))
  expect_equal(as.vector(res[, 1990:2025, "SSP1"]), as.vector(res[, 1990:2025, "SSP2"]))
  expect_equal(as.vector(res[, gridYears, ]), as.vector(x))
  expect_equal(as.vector(res[, , "SSP2"]), as.vector(interpolated[, , "SSP2"]))
})

test_that("both tools handle missing or single scenarios silently", {
  x <- makeGridData()
  noScen <- magclass::new.magpie("DEU", 2000:2001, c("a", "b"), fill = 1)
  expect_equal(toolLastCommonYear(noScen), 2001)
  expect_silent(expect_equal(toolHarmonizeHistory(noScen, lastHistYear = 2000), noScen))
  expect_silent(expect_equal(toolHarmonizeHistory(x[, , "SSP1"], lastHistYear = 2025), x[, , "SSP1"]))
  expect_silent(expect_equal(toolHarmonizeHistory(x, lastHistYear = NULL), x))
})

test_that("toolHarmonizeHistory checks its arguments", {
  x <- makeGridData()
  expect_error(toolHarmonizeHistory(x, lastHistYear = "2025"), "lastHistYear")
  expect_error(toolHarmonizeHistory(x, lastHistYear = 2025, refScenario = "SSPX"), "not found")
  expect_error(toolHarmonizeHistory(x, lastHistYear = 2025, fadeLength = NA), "fadeLength")
})
