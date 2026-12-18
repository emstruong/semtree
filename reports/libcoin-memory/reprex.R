# libcoin: doTest(..., ordered = TRUE) on a covariate with many distinct
# values needs memory quadratic in n * q.
#
# Part 1 shows that the ordered maximally selected statistic can be computed
# from cumulative sums in O(n q) memory, matching doTest() exactly, and that
# doTest() gives the same answer from LinStatExpCov(varonly = TRUE).
# Part 2 measures peak memory and time in fresh child R processes (peak RSS
# from /proc/self/status, so Linux only).
# Part 3 shows a Monte Carlo p-value of exactly 0.
#
# Runtime: about 45 seconds; peak memory about 3.2 GB (the n = 4000 child).

library(libcoin)

# ---- Part 1: cumulative-sum version of the ordered maxselect statistic ----

# ix: integer level codes 1..K of an ordered covariate (all levels present)
# Y:  n x q influence/score matrix
# Returns the maximum over admissible cuts "level <= k" vs "level > k" of the
# two-group conditional statistic, and the maximising k (as doTest's $index).
maxselect_cumsum <- function(ix, Y, teststat, minbucket) {
  n <- NROW(Y)
  n_left <- tabulate(ix) |> cumsum()

  # T_k - E(T_k) for every cut k: K x q, from cumulative level sums
  dev <- rowsum(Y, ix) |> apply(2, cumsum)
  dev <- dev - outer(n_left, colMeans(Y))

  # Cov(T_k) = v_scale[k] * sigma: one q x q matrix shared by all cuts
  sigma <- crossprod(scale(Y, scale = FALSE)) / n
  v_scale <- n_left * (n - n_left) / (n - 1)

  stat <- if (teststat == "quadratic") {
    rowSums((dev %*% solve(sigma)) * dev) / v_scale
  } else {
    (abs(dev) / sqrt(outer(v_scale, diag(sigma)))) |> apply(1, max)
  }

  admissible <- n_left >= minbucket & n - n_left >= minbucket
  stat[!admissible] <- -Inf
  list(TestStatistic = max(stat), index = which.max(stat))
}

set.seed(1)
n <- 300
q <- 7
x <- runif(n)
Y <- matrix(rnorm(n * q), n, q)
Y[x > 0.6, 1] <- Y[x > 0.6, 1] + 0.5
ix <- rank(x) |> as.integer()

lec_full <- LinStatExpCov(X = ix, Y = Y)
lec_varonly <- LinStatExpCov(X = ix, Y = Y, varonly = TRUE)

compare_one <- function(teststat, minbucket) {
  full <- doTest(lec_full, teststat, ordered = TRUE, minbucket = minbucket)
  varonly <- doTest(
    lec_varonly,
    teststat,
    ordered = TRUE,
    minbucket = minbucket
  )
  cs <- maxselect_cumsum(ix, Y, teststat = teststat, minbucket = minbucket)
  data.frame(
    teststat = teststat,
    minbucket = minbucket,
    stat_full = full$TestStatistic,
    stat_varonly = varonly$TestStatistic,
    stat_cumsum = cs$TestStatistic,
    index_full = full$index,
    index_varonly = varonly$index,
    index_cumsum = cs$index,
    row.names = NULL
  )
}

comparison <- rbind(
  compare_one("quadratic", 10L),
  compare_one("maximum", 10L),
  compare_one("quadratic", 50L),
  compare_one("maximum", 50L)
)
cat("== Part 1: doTest() vs cumulative sums (n = 300, q = 7) ==\n")
print(comparison, digits = 10)

# ---- Part 2: peak memory and time of LinStatExpCov() + doTest() ----

# Child script: simulate data, run libcoin, report peak RSS and timings.
child_code <- c(
  "args <- as.numeric(commandArgs(TRUE))",
  "n <- args[1]; q <- args[2]; B <- args[3]; varonly <- args[4] == 1",
  "peak_mb <- function() {",
  "  line <- readLines('/proc/self/status') |>",
  "    Filter(f = function(l) startsWith(l, 'VmHWM:'))",
  "  kb <- line |> substring(7) |>",
  "    stringr::str_remove(stringr::fixed('kB')) |> trimws() |> as.numeric()",
  "  kb / 1024",
  "}",
  "suppressMessages(library(libcoin))",
  "set.seed(1)",
  "x <- runif(n)",
  "Y <- matrix(rnorm(n * q), n, q)",
  "ix <- rank(x) |> as.integer()",
  "t_lec <- system.time(",
  "  lec <- LinStatExpCov(X = ix, Y = Y, nresample = B, varonly = varonly)",
  ")[['elapsed']]",
  "t_quad <- system.time(",
  "  doTest(lec, teststat = 'quadratic', ordered = TRUE, minbucket = 20L)",
  ")[['elapsed']]",
  "t_max <- system.time(",
  "  doTest(lec, teststat = 'maximum', ordered = TRUE, minbucket = 20L)",
  ")[['elapsed']]",
  "cat(n, q, B, as.integer(varonly), length(lec$Covariance), round(peak_mb()),",
  "    t_lec, t_quad, t_max, '\\n')"
)
child_file <- tempfile(fileext = ".R")
writeLines(child_code, child_file)

run_child <- function(n, B, varonly, q = 7) {
  rscript <- file.path(R.home("bin"), "Rscript")
  out <- system2(rscript, c(child_file, n, q, B, varonly), stdout = TRUE)
  out |> trimws() |> strsplit(" ", fixed = TRUE) |> unlist() |> as.numeric()
}

settings <- data.frame(
  n = c(500, 1000, 2000, 4000, 4000, 4000, 4000),
  B = c(99, 99, 99, 99, 99, 999, 9999),
  varonly = c(0, 0, 0, 0, 1, 1, 1)
)
timings <- Map(run_child, settings$n, settings$B, settings$varonly) |>
  do.call(what = rbind) |>
  as.data.frame() |>
  setNames(c(
    "n",
    "q",
    "B",
    "varonly",
    "len_Covariance",
    "peak_MB",
    "sec_LinStatExpCov",
    "sec_doTest_quad",
    "sec_doTest_max"
  ))
cat("\n== Part 2: peak RSS (MB) and elapsed time (s), q = 7 ==\n")
print(timings)

# ---- Part 3: Monte Carlo p-value can be exactly zero ----

set.seed(2)
Y_shift <- Y
Y_shift[x > 0.5, ] <- Y_shift[x > 0.5, ] + 1
B <- 99
mc <- LinStatExpCov(X = ix, Y = Y_shift, nresample = B) |>
  doTest(teststat = "quadratic", ordered = TRUE, minbucket = 10L)
cat("\n== Part 3: Monte Carlo p-value with B = 99 ==\n")
cat("doTest p.value:", mc$p.value, "\n")
cat("(b + 1) / (B + 1) with b = 0:", 1 / (B + 1), "\n")

cat("\n")
sessionInfo() |> print()
