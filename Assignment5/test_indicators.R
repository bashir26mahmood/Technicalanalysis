# test_indicators.R

for (f in c("sma", "ema", "macd", "stdev", "linreg", "rsi",
            "stoch_rsi", "crossover", "crossunder")) source(paste0(f, ".R"))

check <- function(name, ok) {
  if (!isTRUE(ok)) stop("FAIL: ", name)
  cat("PASS:", name, "\n")
}
raises_error <- function(expr) tryCatch({ expr; FALSE }, error = function(e) TRUE)

x <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

#  SMA: compare with stats::filter 
ref <- as.numeric(stats::filter(x, rep(1/3, 3), sides = 1))
check("sma matches stats::filter", isTRUE(all.equal(sma(x, 3), ref[!is.na(ref)])))
check("sma length is n minus period plus 1", length(sma(x, 3)) == length(x) - 3 + 1)
check("sma stops when data is shorter than period", raises_error(sma(c(1, 2), 5)))

#  EMA: compare with a recursive filter 
alpha <- 2 / (3 + 1)
ref <- as.numeric(stats::filter(alpha * x, 1 - alpha, method = "recursive", init = x[1]))
check("ema matches recursive filter", isTRUE(all.equal(ema(x, 3), ref)))
check("ema first value equals first data point", ema(x, 3)[1] == x[1])

#  MACD: parts must agree with ema() 
d <- c(100, 105, 110, 115, 120, 125, 130)
m <- macd(d, short_period = 3, long_period = 5, signal_period = 2)
check("macd line is short ema minus long ema",
      isTRUE(all.equal(m$macd_line, ema(d, 3) - ema(d, 5))))
check("macd signal is ema of macd line", isTRUE(all.equal(m$signal_line, ema(m$macd_line, 2))))
check("macd histogram is line minus signal",
      isTRUE(all.equal(m$histogram, m$macd_line - m$signal_line)))
check("macd of a flat series is zero", all(macd(rep(50, 10), 3, 5, 2)$macd_line == 0))

#  Standard deviation: population formula 
check("stdev matches the population formula",
      isTRUE(all.equal(stdev(x), sqrt(mean((x - mean(x))^2)))))
check("stdev matches sd() rescaled",
      isTRUE(all.equal(stdev(x), sd(x) * sqrt((length(x) - 1) / length(x)))))

#  Linear regression: compare with lm() 
y <- c(3, 5, 4, 8, 9, 12, 11, 15, 14, 18)
for (off in c(0, 1)) {
  res <- linreg(y, 6, off)
  n <- length(y)
  sub <- y[max(1, n - 6 + off):min(n, n - off)]
  idx <- seq_along(sub)
  fit <- lm(sub ~ idx)
  check(paste("linreg slope matches lm, offset", off),
        isTRUE(all.equal(res$slope, unname(coef(fit)[2]))))
  check(paste("linreg intercept matches lm, offset", off),
        isTRUE(all.equal(res$intercept, unname(coef(fit)[1]))))
  check(paste("linreg predicted values match lm, offset", off),
        isTRUE(all.equal(res$predicted_values, unname(fitted(fit)))))
}
check("linreg stops when length is too long", raises_error(linreg(y, 20, 0)))
check("linreg stops when offset is too large", raises_error(linreg(y, 5, 5)))

#  RSI 
p <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
r <- rsi(p, 5)
g <- pmax(diff(p), 0); l <- pmax(-diff(p), 0)
ag <- (mean(g[1:5]) * 4 + g[5]) / 5
al <- (mean(l[1:5]) * 4 + l[5]) / 5
check("rsi first value matches independent calculation",
      isTRUE(all.equal(r[6], 100 - 100 / (1 + ag / al))))
check("rsi has period NA values at the start", sum(is.na(r)) == 5 && all(is.na(r[1:5])))
check("rsi stays between 0 and 100", all(r[!is.na(r)] >= 0 & r[!is.na(r)] <= 100))
check("rsi of a rising series is 100", all(rsi(1:12, 5)[6:12] == 100))

#  StochRSI 
s <- 50 + 10 * sin(1:40 / 3) + (1:40) %% 3
st <- stoch_rsi(s, period = 5, k_period = 3, d_period = 3)
n_rsi <- length(s) - 5
check("stoch_rsi k_line length", length(st$k_line) == n_rsi - 3 + 1)
check("stoch_rsi d_line length", length(st$d_line) == length(st$k_line) - 3 + 1)
check("stoch_rsi stays between 0 and 1",
      all(st$k_line >= 0 & st$k_line <= 1) && all(st$d_line >= 0 & st$d_line <= 1))

#  Crossover and crossunder, checked by hand 
a1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
a2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
check("crossover finds the single Up at position 4",
      identical(crossover(a1, a2),
                c("None", "None", "None", "Up", "None", "None", "None", "None", "None")))
check("crossunder finds no event for a1 under a2",
      identical(crossunder(a1, a2), c("None", rep("False", 8))))
check("crossunder finds True at position 4 when arrays are swapped",
      identical(crossunder(a2, a1),
                c("None", "False", "False", "True", "False", "False", "False", "False", "False")))
check("crossover stops when lengths differ", raises_error(crossover(1:3, 1:4)))
check("crossunder stops when lengths differ", raises_error(crossunder(1:3, 1:4)))

cat("\nALL TESTS PASSED\n")
