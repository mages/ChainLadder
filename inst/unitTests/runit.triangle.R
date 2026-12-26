test.print.triangle <- function() {
  # Test that print(x) returns x; see ?print
  res <- triangle(c(100, 150, 175, 180, 200),
                  c(110, 168, 192, 205),
                  c(115, 169, 202),
                  c(125, 185),
                  c(150)
  )
  checkEquals(res, print(res))
}

test.as.triangle <- function(){
  long <- data.frame(OCC = c(2003, 2003, 2004, 2004, 2004, 2005),
                     DEV = c(2, 3, 1, 2, 3, 1),
                     VAL = c(100, 150, 300, 250, 250, 10))
  
  testTriangle <- structure(c(NA, 300, 10, 100, 250, NA, 150, 250, NA), 
                            .Dim = c(3L, 3L), 
                            .Dimnames = list(OCC = c("2003", "2004", "2005"), 
                                             DEV = c("1", "2", "3")), 
                            class = c("triangle", "matrix"))
  checkEquals(
    as.triangle(long, "OCC", "DEV", "VAL"),
    testTriangle
  )
  }

test.as.triangle.decimal.periods <- function(){
  long <- expand.grid(origin = c(2001, 2001.25, 2001.5, 2002),
                      dev = c(0.25, 0.5, 0.75, 1))
  long$value <- seq_len(nrow(long))
  tri <- as.triangle(long)
  checkEquals(dimnames(tri)$origin, c("2001", "2001.25", "2001.5", "2002"))
  checkEquals(dimnames(tri)$dev, c("0.25", "0.5", "0.75", "1"))
  checkEquals(unname(tri["2001.25", ]), c(2, 6, 10, 14))
}
