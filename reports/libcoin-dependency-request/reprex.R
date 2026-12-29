# What libcoin's LinStatExpCov() + doTest() give a permutation score test
# that coin's user interface does not. Self-contained: no semtree needed.
# The n x q matrix Y plays the role of case-wise model scores, x the
# covariate. Run with `Rscript reprex.R` (Linux: peak memory is read from
# /proc/self/status). Takes about 3-4 minutes.

suppressMessages({
  library(libcoin)
  library(coin)
})

simulate <- function(n, q = 6, seed = 1) {
  set.seed(seed)
  x <- runif(n)
  Y <- matrix(rnorm(n * q), n, q)
  Y[, 1] <- Y[, 1] + 0.3 * (x > 0.6)
  list(x = x, Y = Y)
}

# Hand computations on the centred scores. For the two-group split
# "x <= k-th value", T_k = colSums(Yc[left, ]) has conditional covariance
# N_k (n - N_k) / n * S with S = crossprod(Yc) / (n - 1).
per_cut_quadratic <- function(codes, Y) {
  n <- nrow(Y)
  Yc <- scale(Y, scale = FALSE)
  S_inv <- solve(crossprod(Yc) / (n - 1))
  n_left <- cumsum(tabulate(codes))
  dev <- apply(rowsum(Yc, codes), 2, cumsum)
  rowSums((dev %*% S_inv) * dev) / (n_left * (n - n_left) / n)
}
# One joint quadratic form over all cut indicators: the span of the K cut
# indicators is the span of the K + 1 group dummies, so this is the K-sample
# statistic sum_g n_g ybar_g' S^-1 ybar_g, with K * q degrees of freedom.
joint_quadratic <- function(groups, Y) {
  n <- nrow(Y)
  Yc <- scale(Y, scale = FALSE)
  S_inv <- solve(crossprod(Yc) / (n - 1))
  means <- rowsum(Yc, groups) / as.vector(table(groups))
  sum(as.vector(table(groups)) * rowSums((means %*% S_inv) * means))
}

# ---- Part 1: metric covariate, teststat = "quadratic" ----------------------
cat("== Part 1: metric covariate, quadratic statistic (n = 200, q = 6) ==\n")
d <- simulate(200)
n <- nrow(d$Y)
minbucket <- 20
values <- sort(unique(d$x))
codes <- match(d$x, values)
n_left <- cumsum(tabulate(codes))
admissible <- n_left >= minbucket & n - n_left >= minbucket

lc <- LinStatExpCov(X = codes, Y = d$Y, varonly = TRUE) |>
  doTest(teststat = "quadratic", ordered = TRUE, minbucket = minbucket)
ct <- maxstat_test(
  d$Y ~ d$x,
  teststat = "quadratic",
  minprob = (minbucket - 0.5) / n,
  maxprob = (n - minbucket + 0.5) / n
)
percut <- per_cut_quadratic(codes, d$Y)
percut[!admissible] <- -Inf
first <- min(which(admissible))
last <- max(which(admissible))
groups <- pmin(pmax(codes, first), last + 1)

cat("libcoin doTest(ordered = TRUE) statistic:", lc$TestStatistic,
    " cut index:", lc$index, "\n")
cat("hand: max over cuts of per-cut quadratic:", max(percut),
    " at index:", which.max(percut), "\n")
cat("coin maxstat_test statistic:             ", statistic(ct), "\n")
cat("hand: one joint quadratic over all", sum(admissible),
    "cut indicators:", joint_quadratic(groups, d$Y), "\n")
cat("coin asymptotic df:", ct@distribution@parameters$df,
    "=", sum(admissible), "cuts x", ncol(d$Y), "columns\n")
cat("coin 'best' cutpoint <=", ct@estimates$estimate$cutpoint,
    "; libcoin cut <=", values[lc$index], "\n\n")

# ---- Part 2: ordered factor, teststat = "quadratic" ------------------------
cat("== Part 2: ordered factor with 5 levels, quadratic (n = 300) ==\n")
d <- simulate(300, seed = 2)
f <- cut(d$x, c(0, 0.2, 0.4, 0.6, 0.8, 1), labels = FALSE) |>
  factor(ordered = TRUE)
lc <- LinStatExpCov(X = as.integer(f), Y = d$Y) |>
  doTest(teststat = "quadratic", ordered = TRUE, minbucket = 20)
ct <- maxstat_test(d$Y ~ f, teststat = "quadratic")
ksample <- independence_test(d$Y ~ factor(f, ordered = FALSE),
                             teststat = "quadratic")
percut <- per_cut_quadratic(as.integer(f), d$Y)
cat("level counts:", table(f), "\n")
cat("hand per-cut quadratic statistics:", round(percut[1:4], 4), "\n")
cat("libcoin ordered maxselect:", lc$TestStatistic,
    " cut: levels <=", lc$index, "\n")
cat("coin maxstat_test quadratic:", statistic(ct), "\n")
cat("coin unordered 5-sample independence_test:", statistic(ksample), "\n")
cat("hand joint quadratic over the 4 ordered cuts:",
    joint_quadratic(as.integer(f), d$Y), "\n\n")

# ---- Parts 3 and 4: teststat = "maximum", B = 9999, time and peak memory ---
# Both packages compute the same statistic here. Each run is a fresh Rscript
# child so that peak RSS (VmHWM) belongs to that run alone.
child_code <- c(
  "args <- commandArgs(TRUE)",
  "impl <- args[1]; n <- as.numeric(args[2]); B <- as.numeric(args[3])",
  "kb <- function(field) {",
  "  line <- Filter(function(l) startsWith(l, field),",
  "                 readLines('/proc/self/status'))",
  "  as.numeric(strsplit(trimws(substring(line, nchar(field) + 1)), ' ',",
  "             fixed = TRUE)[[1]][1]) / 1024",
  "}",
  "suppressMessages({library(libcoin); library(coin)})",
  "set.seed(1); q <- 6; minbucket <- 20",
  "x <- runif(n); Y <- matrix(rnorm(n * q), n, q)",
  "Y[, 1] <- Y[, 1] + 0.3 * (x > 0.6)",
  "values <- sort(unique(x)); codes <- match(x, values)",
  "base <- kb('VmRSS:')",
  "set.seed(42)",
  "sec <- system.time(",
  "  if (impl == 'coin') {",
  "    ct <- maxstat_test(Y ~ x, teststat = 'maximum',",
  "      minprob = (minbucket - 0.5) / n, maxprob = (n - minbucket + 0.5) / n,",
  "      distribution = approximate(nresample = B))",
  "    res <- c(statistic(ct), pvalue(ct), ct@estimates$estimate$cutpoint)",
  "  } else {",
  "    lt <- LinStatExpCov(X = codes, Y = Y, nresample = B,",
  "      varonly = impl == 'libcoin_varonly')",
  "    lt <- doTest(lt, teststat = 'maximum', ordered = TRUE,",
  "      minbucket = minbucket)",
  "    res <- c(lt$TestStatistic, lt$p.value, values[lt$index])",
  "  }",
  ")[['elapsed']]",
  "cat(format(c(res, sec, base, kb('VmHWM:')), digits = 15), '\\n')"
)
child_file <- tempfile(fileext = ".R")
writeLines(child_code, child_file)
run_child <- function(impl, n, B = 9999) {
  out <- system2(file.path(R.home("bin"), "Rscript"),
                 c(child_file, impl, n, B), stdout = TRUE)
  num <- scan(text = out, quiet = TRUE)
  data.frame(impl = impl, n = n, B = B, statistic = num[1], p.value = num[2],
             cutpoint = num[3], sec = num[4], base_MB = round(num[5]),
             peak_MB = round(num[6]))
}
runs <- expand.grid(
  impl = c("coin", "libcoin", "libcoin_varonly"),
  n = c(500, 1000),
  stringsAsFactors = FALSE
)
runs <- rbind(runs, data.frame(impl = c("libcoin", "libcoin_varonly"),
                               n = 2000))
cat("== Parts 3 and 4: maximum statistic, q = 6, B = 9999, minbucket = 20 ==\n")
timings <- Map(run_child, runs$impl, runs$n) |> do.call(what = rbind)
rownames(timings) <- NULL
print(timings, digits = 8)
cat("coin at n = 2000 is left out: it takes about 4 minutes on its own.\n\n")

sessionInfo()
