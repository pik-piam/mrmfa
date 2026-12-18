years <- 1990:2020
countries <- c("AAA", "BBB", "CCC", "DDD")
endUses <- c("a", "b", "c")

# GDP per capita grows exponentially with country-specific levels
gdpLevels <- c(AAA = 2000, BBB = 10000, CCC = 30000, DDD = 5000)
gdppc <- magclass::new.magpie(countries, years, "gdp", sets = c("region", "year", "variable"))
for (country in countries) {
  gdppc[country, , ] <- gdpLevels[[country]] * exp(0.02 * (years - 1990))
}

# true log-ratio model: log(a / c) = 1 - 0.3 log(gdp) + effect, log(b / c) = -2 + 0.2 log(gdp) + effect
countryEffect <- c(AAA = 0.2, BBB = -0.1, CCC = -0.1, DDD = 0)
trueShares <- function(country, year) {
  logGdp <- log(as.numeric(gdppc[country, year, ]))
  ratios <- exp(c(1 - 0.3 * logGdp, -2 + 0.2 * logGdp) + countryEffect[[country]])
  return(c(ratios, 1) / (1 + sum(ratios)))
}

observed <- magclass::new.magpie(countries[1:3], years, endUses, sets = c("region", "year", "End Use"), fill = NA)
observedYears <- list(AAA = c(1995, 2000, 2010), BBB = c(2000, 2005, 2015), CCC = c(1990, 2020))
for (country in names(observedYears)) {
  for (year in observedYears[[country]]) {
    observed[country, year, ] <- trueShares(country, year)
  }
}

test_that("shares are complete, bounded, sum to one and keep observations", {
  fit <- toolFitEndUseShares(observed, gdppc)
  shares <- fit$shares
  expect_false(anyNA(shares))
  expect_true(all(shares >= 0 & shares <= 1))
  expect_equal(as.vector(magclass::dimSums(shares, dim = 3)), rep(1, length(countries) * length(years)))
  for (country in names(observedYears)) {
    for (year in observedYears[[country]]) {
      expect_equal(as.vector(shares[country, year, ]), trueShares(country, year))
    }
  }
})

test_that("the slope over log GDP per capita is recovered", {
  fit <- toolFitEndUseShares(observed, gdppc)
  expect_equal(unname(fit$slope), c(-0.3, 0.2), tolerance = 1e-8)
})

test_that("countries without observations follow the common curve and deviations fade out", {
  fit <- toolFitEndUseShares(observed, gdppc, fadeYears = 5)
  # DDD has no observations and the true effect zero; the common intercept is the mean effect
  meanEffect <- mean(countryEffect[c("AAA", "BBB", "CCC")])
  logGdp <- log(as.numeric(gdppc["DDD", 2000, ]))
  ratios <- exp(c(1 - 0.3 * logGdp, -2 + 0.2 * logGdp) + meanEffect)
  expect_equal(as.vector(fit$shares["DDD", 2000, ]), c(ratios, 1) / (1 + sum(ratios)))
  # far before the first observation of BBB, its deviation has decayed to the common curve
  logGdp <- log(as.numeric(gdppc["BBB", 1990, ]))
  ratiosCommon <- exp(c(1 - 0.3 * logGdp, -2 + 0.2 * logGdp) + meanEffect)
  ratiosOwn <- exp(c(1 - 0.3 * logGdp, -2 + 0.2 * logGdp) + countryEffect[["BBB"]])
  bbb1990 <- as.vector(fit$shares["BBB", 1990, ])
  expect_lt(max(abs(bbb1990 - c(ratiosCommon, 1) / (1 + sum(ratiosCommon)))),
            max(abs(bbb1990 - c(ratiosOwn, 1) / (1 + sum(ratiosOwn)))))
  expect_equal(sum(fit$limit), 1)
  expect_setequal(fit$deviation$country, c("AAA", "BBB", "CCC"))
})

test_that("the between estimator follows differences between countries only", {
  # shares constant over time within each country, but differing between countries along a curve
  constantObserved <- magclass::new.magpie(countries[1:3], years, c("a", "b"),
                                           sets = c("region", "year", "End Use"), fill = NA)
  for (country in names(observedYears)) {
    meanLogGdp <- mean(log(as.numeric(gdppc[country, observedYears[[country]], ])))
    ratio <- exp(1 - 0.3 * meanLogGdp)
    for (year in observedYears[[country]]) {
      constantObserved[country, year, ] <- c(ratio, 1) / (1 + ratio)
    }
  }
  between <- toolFitEndUseShares(constantObserved, gdppc, estimator = "between")
  within <- toolFitEndUseShares(constantObserved, gdppc, estimator = "within")
  expect_equal(unname(between$slope), -0.3, tolerance = 1e-8)
  expect_equal(unname(within$slope), 0, tolerance = 1e-8)
  expect_error(toolFitEndUseShares(constantObserved, gdppc, estimator = "other"))
})

test_that("invalid input raises errors", {
  expect_error(toolFitEndUseShares(observed[, , "a"], gdppc), "at least two end uses")
  expect_error(toolFitEndUseShares(observed, gdppc[, 2000:2020, ]), "must be contained in gdppc")
  empty <- observed
  empty[, , ] <- NA
  expect_error(toolFitEndUseShares(empty, gdppc), "no complete composition")
})

test_that("deviations are interpolated inside and fade outside the observed period", {
  deviation <- toolFadeDeviation(years = 1:7, observedYears = c(3, 5), observedDeviation = c(1, 3), fadeYears = 1)
  expect_equal(deviation[3:5], c(1, 2, 3))
  expect_equal(deviation[1:2], exp(c(-2, -1)))
  expect_equal(deviation[6:7], 3 * exp(c(-1, -2)))
  expect_equal(toolFadeDeviation(1:3, integer(0), numeric(0), 1), c(0, 0, 0))
})
