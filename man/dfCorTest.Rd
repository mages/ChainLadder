\name{dfCorTest}
\alias{dfCorTest}
\encoding{UTF-8}
\title{ Testing for Correlations between Subsequent Development Factors }
\description{
  One of the main assumptions underlying the chain ladder
  method is the uncorrelatedness of subsequent development factors. 
  The function tests this assumption.
}
\usage{
dfCorTest(Triangle, ci = .5)
}
%- maybe also 'usage' for other objects documented here.
\arguments{
  \item{Triangle}{cumulative claims triangle.  Assume columns are the development
    period, use transpose otherwise.
    A (mxn)-matrix \eqn{C_{ik}} 
    which is filled for \eqn{k \leq n+1-i; i=1,\ldots,m; m\geq n }, see
    \code{\link{qpaid}} for how to use (mxn)-development triangles with
    m<n, say higher development period frequency (e.g. quarterly) than
    origin period frequency (e.g. accident years).}
  \item{ci}{confidence interval. Default: .5. A confidence interval is 
  a type of interval estimate, computed from the statistics of the observed data, 
  that might contain the true value of an unknown population parameter. 
  The interval has an associated confidence level that quantifies 
  the level of confidence that the parameter lies in the interval. 
  }
}
\details{
As described in Mack's 1994 paper, a procedure is designed to test for correlations between subsequent development factors.
  
The usual test for uncorrelatedness requires that we have identically distributed pairs of observations which come from a Normal distribution. Both conditions are usually not fulfilled for adjacent columns of development factors. Spearman's correlation coefficient is therefore used.
  
The metric calculated by the procedure described returns a statistic \eqn{T} that is assumed to be Normally Distributed. It is therefore possible to define a confidence interval threshold in order to evaluate the outcome of the test.
}
\value{
  dfCorTest returns a list with the following elements
  \item{T_stat}{summary statistic}
  \item{Var}{variance of the resulting distribution}
  \item{Range}{vector of the range corresponding to the confidence interval threshold selected}
  \item{ci}{confidence interval}
  }
\references{
\cite{Mack, T., Measuring the Variability of Chain Ladder Reserve Estimates, \emph{Casualty Actuarial Society Forum}, Spring 1994}

}
\author{Marco De Virgilis \email{devirgilis.marco@gmail.com}}
\note{
  Additional references for further reading:
  
  \cite{Thomas Mack. Distribution-free calculation of the standard error of chain ladder reserve estimates. \emph{Astin Bulletin}. Vol. 23. No 2. 1993. pp.213:225}

  \cite{Thomas Mack. The standard error of chain ladder reserve estimates: Recursive calculation and inclusion of a tail factor. \emph{Astin Bulletin}. Vol. 29. No 2. 1999. pp.361:366}
  
  \cite{Venter, G.G., Testing the Assumptions of Age-to-Age Factors, \emph{Proceedings of the Casualty Actuarial Society} LXXXV, 1998, pp. 807-847}

}
\seealso{ See also \code{\link{qpaid}} for dealing with non-square triangles,  
  \code{\link{cyEffTest}} for the test for calendar year effect,
  \code{\link{chainladder}} for the chain-ladder method,
  \code{\link{summary.dfCorTest}},  
  \code{\link{plot.dfCorTest}}
  }

\examples{# Before actually applying the Chain Ladder technique it is necessary to check
# whether the Development Factors are correlated

# Apply the function to the triangle and save the output into the variable test
test <- dfCorTest(RAA)

# Plot the confidence interval and the test metric
plot(test)

# The metric is within the confidence interval, therefore the Development Factors are not correlated

# Print the summary table
summary(test)

# Print only the main outcomes
print(test)
# The test has returned a negative outcome. This means that the triangle is 
# not affected by Development Factor Correlation and therefore the chain ladder method 
# can be applied.
}
\keyword{tests}