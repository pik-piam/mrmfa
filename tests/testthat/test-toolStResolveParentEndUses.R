items <- c("Buildings", "Infrastructure", "Construction", "Machinery", "Products",
           "Automotive", "Other Transport", "Transport")
defaultSubShares <- c("Buildings" = 0.6, "Infrastructure" = 0.4, "Automotive" = 0.8, "Other Transport" = 0.2)

makeObserved <- function() {
  x <- magclass::new.magpie(c("AAA", "BBB"), c(2000, 2010), items, fill = 0,
                            sets = c("region", "year", "End Use"))
  # AAA reports buildings and infrastructure in 2000 (ratio 3:1), only construction in 2010
  x["AAA", 2000, c("Buildings", "Infrastructure", "Machinery", "Products", "Transport")] <- c(0.3, 0.1, 0.2, 0.2, 0.2)
  x["AAA", 2010, c("Construction", "Machinery", "Products", "Automotive", "Other Transport")] <-
    c(0.4, 0.2, 0.2, 0.1, 0.1)
  # BBB reports only parents; no observation in 2010
  x["BBB", 2000, c("Construction", "Machinery", "Products", "Transport")] <- c(0.5, 0.2, 0.1, 0.2)
  x["BBB", 2010, ] <- NA
  return(x)
}

test_that("parents are split with own sub-shares where reported, else with defaults", {
  out <- toolStResolveParentEndUses(makeObserved(), defaultSubShares)
  expect_setequal(magclass::getItems(out, dim = 3),
                  c("Buildings", "Infrastructure", "Machinery", "Products", "Automotive", "Other Transport"))
  # AAA 2010: own construction sub-share 0.75
  expect_equal(as.vector(out["AAA", 2010, c("Buildings", "Infrastructure")]), c(0.3, 0.1))
  # AAA 2000: own transport sub-share from 2010 (0.5)
  expect_equal(as.vector(out["AAA", 2000, c("Automotive", "Other Transport")]), c(0.1, 0.1))
  # BBB 2000: default sub-shares
  expect_equal(as.vector(out["BBB", 2000, c("Buildings", "Infrastructure", "Automotive", "Other Transport")]),
               c(0.3, 0.2, 0.16, 0.04))
  # sums are kept and missing observations stay missing
  expect_equal(as.vector(magclass::dimSums(out[, 2000, ], dim = 3)), c(1, 1))
  expect_true(all(is.na(out["BBB", 2010, ])))
})

test_that("missing items raise an error", {
  expect_error(toolStResolveParentEndUses(makeObserved()[, , "Transport", invert = TRUE], defaultSubShares),
               "lacks the items")
})
