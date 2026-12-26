test.MultiChainLadder.NA.upper.left <- function() {
  data(GenIns, package = "ChainLadder")
  tri <- GenIns
  tri[1, 1] <- NA
  pdf(NULL)
  on.exit(dev.off())
  # NA in the only, the first or the second triangle
  for (Triangles in list(list(tri), list(tri, GenIns^0.98), list(GenIns^0.98, tri))) {
    fit <- MultiChainLadder(Triangles, fit.method = "OLS")
    s <- summary(fit)
    checkEquals(nrow(s@rstandard), nrow(s@fitted.values))
    plot(fit)
  }
  # residuals (weighted by 1 / sqrt(x)) and fitted values are aligned
  fit <- MultiChainLadder(list(tri), fit.method = "OLS")
  x <- GenIns[2:9, 1]
  y <- fitted(fit)[[1]][, 1] + residuals(fit)[[1]][, 1] * sqrt(x)
  checkEquals(y, GenIns[2:9, 2], check.attributes = FALSE)
}
