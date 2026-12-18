sectors <- c("Construction", "Machinery", "Products", "Transport")
refined <- c("Buildings", "Infrastructure", "Machinery", "Products", "Automotive", "Other Transport")
subShares <- c("Buildings" = 0.6, "Infrastructure" = 0.4, "Automotive" = 0.75, "Other Transport" = 0.25)

test_that("parent values are copied to refined end uses without sub-shares", {
  x <- magclass::new.magpie("GLO", names = sectors, sets = c("region", "year", "End Use"), fill = c(50, 20, 10, 15))
  out <- toolStRefineEndUses(x)
  expect_equal(magclass::getItems(out, dim = 3), refined)
  expect_equal(magclass::getSets(out)[[3]], "End Use")
  expect_equal(as.vector(out), c(50, 50, 20, 10, 15, 15))
})

test_that("sub-shares split parent values and conserve totals", {
  x <- magclass::new.magpie("GLO", names = sectors, sets = c("region", "year", "End Use"), fill = c(0.5, 0.2, 0.1, 0.2))
  out <- toolStRefineEndUses(x, subShares = subShares)
  expect_equal(as.vector(out), c(0.3, 0.2, 0.2, 0.1, 0.15, 0.05))
  expect_equal(sum(out), 1)
})

test_that("missing sectors or sub-shares raise errors", {
  x <- magclass::new.magpie("GLO", names = sectors, sets = c("region", "year", "End Use"), fill = 1)
  expect_error(toolStRefineEndUses(x[, , "Transport", invert = TRUE]), "lacks the end-use sectors Transport")
  expect_error(toolStRefineEndUses(x, subShares = subShares[1:3]), "subShares must contain")
})
