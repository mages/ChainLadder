# Author: Marco De Virgilis
# Rationale: Set of functions to test different metrics of run off triangles.
# In particular:
# Calendar Year Effect
# Test Correlation between subsequent development factor
# Check level of inflation year on year


# Calendar Year Effect ----------------------------------------------------

cyEffTest <- function(Triangle, ci = 0.95) {
    if (ci == 1) {
        stop("Select a confidence level less than 1")
    }
    
    Triangle <- checkTriangle(Triangle)
    
    if (ncol(Triangle) < 3) {
        stop("Triangle must have at least 3 development periods.")
    }
    
    # Calculate ata preserving row alignment for calendar-year diagonals
    
    atatriangle <- ata(Triangle, NArow.rm = FALSE)
    
    # Check smaller or larger ata
    
    S_L_Triangle <- apply(atatriangle, 2, function(x) {
        ifelse(x < median(x, na.rm = TRUE), "S", ifelse(x > median(x, na.rm = TRUE), "L", "*"))
    })
    
    # Collect the calendar-year anti-diagonals with at least two observations
    
    diags <- split(S_L_Triangle, row(S_L_Triangle) + col(S_L_Triangle))
    keep <- vapply(diags, function(x) sum(!is.na(x)) >= 2L, logical(1))
    S_L_Diags <- diags[keep]
    
    if (length(S_L_Diags) == 0L) {
        stop("Not enough observations to compute calendar year effect.")
    }
    
    # create final dataframe
    
    k_len <- length(S_L_Diags)
    df <-
      data.frame(
        j = as.integer(names(S_L_Diags)) - 1L,
        S_j = rep(NA_real_, k_len),
        L_j = rep(NA_real_, k_len),
        Z_j = rep(NA_real_, k_len),
        n = rep(NA_real_, k_len),
        m = rep(NA_real_, k_len),
        E_Zj = rep(NA_real_,
                   k_len),
        Var_Zj = rep(NA_real_, k_len)
      )
    
    for (i in seq_len(k_len)) {
        df$S_j[i] <- sum(S_L_Diags[[i]] == "S", na.rm = TRUE)
        df$L_j[i] <- sum(S_L_Diags[[i]] == "L", na.rm = TRUE)
        df$Z_j[i] <- min(df$S_j[i], df$L_j[i])
        df$n[i] <- df$S_j[i] + df$L_j[i]
        df$m[i] <- floor((df$n[i] - 1)/2)
        df$E_Zj[i] <- df$n[i]/2 - choose(df$n[i] - 1, df$m[i]) * df$n[i]/2^(df$n[i])
        df$Var_Zj[i] <- df$n[i] * (df$n[i] - 1)/4 - choose(df$n[i] - 1, df$m[i]) * df$n[i] * (df$n[i] - 1)/2^(df$n[i]) + df$E_Zj[i] - df$E_Zj[i]^2
    }
    
    # calculate final metrics
    
    Z_j <- sum(df$Z_j)
    E_Zj <- sum(df$E_Zj)
    Var_Zj <- sum(df$Var_Zj)
    Range <- c(E_Zj - qnorm(ci + (1 - ci)/2, 0, 1) * sqrt(Var_Zj), E_Zj + qnorm(ci + (1 - ci)/2, 0, 1) * sqrt(Var_Zj))
    
    output <- list(test_table = df, Z = Z_j, E = E_Zj, Var = Var_Zj, Range = Range, ci = ci)
    class(output) <- c("cyEffTest", class(output))
    return(output)
    
}

# function to plot the ci of a cyEffTest class

plot.cyEffTest <- function(x, type = "l", xlab = "Z", ylab = "Density", main = "Calendar Year Effect", col.area ="gray", border = NA, ...) {
    x_seq <- seq(x$E - qnorm(0.9999 + (1 - 0.9999)/2, 0, 1) * sqrt(x$Var), x$E + qnorm(0.9999 + (1 - 0.9999)/2, 0, 1) * sqrt(x$Var), 0.01)
    cord.x <- c(x$Range[1], seq(x$Range[1], x$Range[2], 0.01), x$Range[2])
    cord.y <- c(0, dnorm(seq(x$Range[1], x$Range[2], 0.01), x$E, sqrt(x$Var)), 0)
    
    plot(x_seq, dnorm(x_seq, x$E, sqrt(x$Var)), type = type, xlab = xlab, ylab = ylab, main = main, ...)
    polygon(cord.x, cord.y, col = col.area, border = border)
    segments(x$Z, 0, x$Z, dnorm(x$Z, x$E, sqrt(x$Var)), lwd = 2)
    
}

# function to print the results of a cyEffTest class

print.cyEffTest <- function(x, ...) {
    cat("Calendar Year Effect")
    cat("\n\n")
    cat("Z =", x$Z)
    cat("\n\n")
    cat(x$ci * 100, "%-Range = ( ", x$Range[1], " ; ", x$Range[2], " )", sep = "")
    cat("\n\n")
    cat("Calendar Year Effect:", !(x$Z >= x$Range[1] & x$Z <= x$Range[2]))
}

# summary function of a cyEffTest class

summary.cyEffTest <- function(object, ...) {
    
  table <- object$test_table
    
  totals <- as.data.frame(c(sum(object$test_table$Z_j), sum(object$test_table$E_Zj), sum(object$test_table$Var_Zj)))
  rownames(totals) <- c("Z", "E[Z]", "Var[Z]")
  colnames(totals) <- c("Totals")
    
  range <- as.data.frame(c(object$Range[1], object$Range[2]))
  rownames(range) <- c("Lower", "Upper")
  colnames(range) <- c("Value")
  
  output <- list(Table = table, Totals = totals, Range = range)
    
  return(output)
}


# DF Correlation ----------------------------------------------------

dfCorTest <- function(Triangle, ci = .5) {
    if (ci == 1) {
        stop("Select a confidence level less than 1")
    }
    
    Triangle <- checkTriangle(Triangle)
    
    n <- dim(Triangle)[2]
    
    if (n < 3) {
        stop("Triangle must have at least 3 development periods.")
    }
    
    atatriangle <- ata(Triangle, NArow.rm = FALSE)
    
    # Count paired observations per adjacent development-factor column pair
    
    n_pairs <- vapply(seq_len(n - 2), function(i) {
        sum(!is.na(atatriangle[, i]) & !is.na(atatriangle[, i + 1]))
    }, integer(1))
    valid <- which(n_pairs >= 2L)
    
    if (length(valid) == 0L) {
        stop("Not enough paired observations to compute development factor correlation.")
    }
    
    # calculate rank correlation
    
    cor_fun <- function(i, Triangle) {
        cor(Triangle[, i], Triangle[, i + 1], method = "spearman", use = "pairwise.complete.obs")
    }
    
    T_k <- vapply(valid, cor_fun, numeric(1), Triangle = atatriangle)
    w <- n_pairs[valid] - 1L
    keep <- !is.na(T_k)
    
    if (!any(keep)) {
        stop("Unable to compute development factor correlation.")
    }
    
    T_k <- T_k[keep]
    w <- w[keep]
    
    T_final <- weighted.mean(T_k, w)
    
    Var_T <- 1 / sum(w)
    
    Range <- c(-qnorm(ci + (1 - ci)/2, 0, 1) * sqrt(Var_T), qnorm(ci + (1 - ci)/2, 0, 1) * sqrt(Var_T))
    
    #return summary statistics
    
    output <- list(T_stat = T_final, Var = Var_T, Range = Range, ci = ci)
    class(output) <- c("dfCorTest", class(output))
    return(output)
    
}

# function to plot the ci of a dfCorTest class

plot.dfCorTest <- function(x, type = "l", xlab = "T", ylab = "Density", main = "Development Factor Correlation", col.area ="gray", border = NA, ...) {
    
    x_seq <- seq(-qnorm(0.9999 + (1 - 0.9999)/2, 0, 1) * sqrt(x$Var), qnorm(0.9999 + (1 - 0.9999)/2, 0, 1) * sqrt(x$Var), 0.01)
    cord.x <- c(x$Range[1], seq(x$Range[1], x$Range[2], 0.01), x$Range[2])
    cord.y <- c(0, dnorm(seq(x$Range[1], x$Range[2], 0.01), 0, sqrt(x$Var)), 0)
    
    plot(x_seq, dnorm(x_seq, 0, sqrt(x$Var)), type = type, xlab = xlab, ylab = ylab, main = main, ...)
    polygon(cord.x, cord.y, col = col.area, border = border)
    segments(x$T_stat, 0, x$T_stat, dnorm(x$T_stat, 0, sqrt(x$Var)), lwd = 2)
    
}

# function to print the results of a dfCorTest class

print.dfCorTest <- function(x, ...) {
    cat("Development Factor Correlation")
    cat("\n\n")
    cat("T =", x$T_stat)
    cat("\n\n")
    cat(x$ci * 100, "%-Range = ( ", x$Range[1], " ; ", x$Range[2], " )", sep = "")
    cat("\n\n")
    cat("Development Factor Correlation:", !(x$T_stat >= x$Range[1] & x$T_stat <= x$Range[2]))
}

# summary function of a dfCorTest class

summary.dfCorTest <- function(object, ...) {
    table <- object$test_table
    
    results <- as.data.frame(c(object$T_stat, 0, object$Var))
    rownames(results) <- c("T", "E[T]", "Var[T]")
    colnames(results) <- c("Value")
    
    
    range <- as.data.frame(c(object$Range[1], object$Range[2]))
    rownames(range) <- c("Lower", "Upper")
    colnames(range) <- c("Value")
    
    output <- list(Results = results, Range = range)
    
    
    return(output)
}

# AY Inflation ------------------------------------------------------------

# defining function that calculates rates considering an exponential model

expInfl <- function(i, Triangle) {
  
  Triangle <- checkTriangle(Triangle)
  
  n <- dim(Triangle)[1]  
  
  # Fit the model
  
  model <- lm(log(y) ~ x, data = data.frame(y = Triangle[, i], x = 1:n))
  
  fl_rate <- exp(model$coefficients[2]) - 1
  
  # extract residuals and fitted values to calculate the R2
  
  r <- model$residuals
  
  f <- model$fitted.values
  
  mss <- sum((f - mean(f))^2)
  
  rss <- sum(r^2)
  
  # create final vector retain only needed metrics
  
  final <- c(fl_rate, mss/(mss + rss), length(f))
  
  names(final) <- c("rate", "R2", "Points")
  
  return(final)
  
}

# apply the function to a triangle

checkTriangleInflation <- function(Triangle) {
  
  Triangle <- checkTriangle(Triangle)
  
  n <- dim(Triangle)[1]
  
  summ <- sapply(1:(n - 1), expInfl, Triangle)
  
  # create final output retaining only summary statistics
  
  output <- list(Triangle = Triangle, summ_table = summ)
  
  class(output) <- c("checkTriangleInflation", class(output))
  
  return(output)
  
}

# function to plot the inflation from a checkTriangleInflation class

plot.checkTriangleInflation <- function(x, col.line="black", type="b", xlab="dev. period", ylab=NULL, ...){
  
  # transform the trinagle into a data.frame to make it work with the xyplot function
  
  dft<-as.data.frame(x$Triangle)
  
  # create variable n from the triangle dimensions
  
  n<-nrow(x$Triangle)  
  
  # filter prevuiously created df in order to retain only needed rows
  
  df<-dft[which(!is.na(dft$value) & dft$origin!=n), ]
  
  # plot function with regression
  
  xyplot(
    value ~ dev | factor(origin),
    data = df,
    type = type,
    as.table = TRUE,
    xlab = xlab,
    ylab = ylab,
    
    panel = function(x, y, ...) {
      panel.xyplot(x, y, ...)
      fm <- lm(log(y) ~ x)
      panel.lines(x, exp(fitted(fm)), col.line = col.line)
    },
    
    ylim = c(0,1.15*max(df$value,na.rm=TRUE)), ...)
  
}

# function to print the results of a checkTriangleInflation class

print.checkTriangleInflation <- function(x, ...){
  
  colnames(x$summ_table)<-as.character(1:ncol(x$summ_table))
  cat("Triangle Inflation Calculation")
  cat("\n\n")
  print(x$summ_table)
  
}

# summary function for a checkTriangleInflation class

summary.checkTriangleInflation <- function(object, ...){

  summ_table <- object$summ_table
   
  colnames(summ_table)<-as.character(1:ncol(object$summ_table))
   
  return(summ_table)
  
}
