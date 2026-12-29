# libcoin: ordered maximally selected tests on a covariate with many distinct values use memory quadratic in n * q

To: Torsten Hothorn (libcoin maintainer)

## Summary

`LinStatExpCov(X = <integer codes>, Y = Y)` followed by
`doTest(..., ordered = TRUE)` is a very convenient way to get a maximally
selected (max-over-cutpoints) conditional test for a continuous covariate. With
a covariate that has `n` distinct values and an `n x q` matrix `Y`, though, the
default `LinStatExpCov()` call stores the full `(n q) x (n q)` covariance of the
linear statistic. That costs `(n q)^2 / 2` doubles of memory and quadratic time,
although the ordered maxselect test needs only one `q x q` covariance per
cutpoint. With `q = 7` and `B = 99` resamples, peak memory is about 3.2 GB at
`n = 4000` and grows about 4-fold each time `n` doubles. (An independent review
of our code measured 3.8 GB in the same setting.)

The same test gives identical results with `varonly = TRUE` and then needs
81 MB and 0.1 s. So the full covariance is computed but not used by the
ordered maxselect path. The only remaining large object is the
`(n q) x B` matrix of permuted linear statistics.

There is also a small, separate point: Monte Carlo p-values are `b / B`, so
they can be exactly 0.

We hit this in semtree, which uses libcoin for permutation score tests in
structural equation model trees. The reprex below does not use semtree.

## Environment

- R 4.6.2 (2026-10-29), x86_64-pc-linux-gnu, Ubuntu 24.04.5 LTS, OpenBLAS 0.3.26
- libcoin 1.0-13, mvtnorm 1.5-0
- 4 cores, 15 GB RAM

## Minimal reproducible example

Everything is in [`reprex.R`](reprex.R), which runs with `Rscript reprex.R`.
It takes about 50 seconds and peaks at about 3.2 GB in a child process.
Measuring peak RSS reads `/proc/self/status`, so it works on Linux only. Here
is the core of it:

```r
library(libcoin)
set.seed(1)
n <- 4000
q <- 7
x <- runif(n)                      # continuous covariate, n distinct values
Y <- matrix(rnorm(n * q), n, q)    # score-like influence functions
ix <- rank(x) |> as.integer()      # integer codes -> X is treated as a factor

lec <- LinStatExpCov(X = ix, Y = Y, nresample = 99)   # ~3.2 GB, ~22 s
length(lec$Covariance)                                 # 392014000 = (nq)(nq+1)/2
doTest(lec, teststat = "quadratic", ordered = TRUE, minbucket = 20L)
doTest(lec, teststat = "maximum", ordered = TRUE, minbucket = 20L)
```

The script has three parts:

1. A 15-line function, `maxselect_cumsum()`, computes the ordered maxselect
   statistic from cumulative sums. Its `TestStatistic` and `index` agree with
   `doTest()` to all printed digits, for both test statistics and two
   `minbucket` values. It is checked against both `varonly = FALSE` and
   `varonly = TRUE`.
2. Peak RSS and elapsed time, each measured in a fresh `Rscript` child process.
3. A Monte Carlo p-value of 0.

Output of `Rscript reprex.R` (session info trimmed to the lines above):

```
== Part 1: doTest() vs cumulative sums (n = 300, q = 7) ==
   teststat minbucket    stat_full stat_varonly  stat_cumsum index_full
1 quadratic        10 21.587847961 21.587847961 21.587847961         25
2   maximum        10  3.297737848  3.297737848  3.297737848        226
3 quadratic        50 14.868181698 14.868181698 14.868181698        226
4   maximum        50  3.297737848  3.297737848  3.297737848        226
  index_varonly index_cumsum
1            25           25
2           226          226
3           226          226
4           226          226

== Part 2: peak RSS (MB) and elapsed time (s), q = 7 ==
     n q    B varonly len_Covariance peak_MB sec_LinStatExpCov sec_doTest_quad
1  500 7   99       0        6126750     110             0.309           0.008
2 1000 7   99       0       24503500     252             1.237           0.018
3 2000 7   99       0       98007000     836             5.455           0.033
4 4000 7   99       0      392014000    3171            21.952           0.073
5 4000 7   99       1              0      81             0.024           0.077
6 4000 7  999       1              0     273             0.230           0.773
7 4000 7 9999       1              0    2196             1.871           7.379
  sec_doTest_max
1          0.002
2          0.005
3          0.010
4          0.019
5          0.019
6          0.403
7          5.428

== Part 3: Monte Carlo p-value with B = 99 ==
doTest p.value: 0 
(b + 1) / (B + 1) with b = 0: 0.01 
```

## Observed vs expected

Observed:

- With the default `varonly = FALSE`, each doubling of `n` multiplies peak
  memory by about 4 (110, 252, 836, 3171 MB) and multiplies the time of
  `LinStatExpCov()` by about 4 (0.3, 1.2, 5.5, 22 s).
- At `n = 4000`, `q = 7`, the `Covariance` slot alone has 392,014,000 doubles,
  which is 2.9 GiB.
- `doTest()` itself takes under 0.1 s, so nearly all of the cost is in building
  the covariance.
- With `varonly = TRUE`, `doTest()` returns exactly the same `TestStatistic`,
  `index` and (for the same seed) p-value. Memory then grows with `n q B`
  (81, 273, 2196 MB for `B` = 99, 999, 9999), because the `(n q) x B` matrix
  `PermutedLinearStatistic` is stored.

Expected: an ordered maxselect test over the `n - 1` cutpoints of one covariate
should need `O(n q)` memory, plus `O(q^2)` for a single covariance matrix. It
should not need `O((n q)^2)`. With resampling, it should not need to keep all
`n q B` permuted linear statistics either.

## Cause

When `X` is a factor with `K` levels (here `K = n`), libcoin's linear statistic
is `T = vec(sum_i x_i y_i^T)`, of length `K q`. Its conditional covariance is

    Cov(T) = n / (n - 1) * (diag(n_k) - n_. n_.^T / n) (x) Sigma_Y

where `n_k` are the level counts and `Sigma_Y = crossprod(Yc) / n`.
`LinStatExpCov()` stores this as a packed `(K q) x (K q)` matrix, which is
`(K q)(K q + 1) / 2` doubles.

The ordered maxselect test compares `level <= k` with `level > k`. For each cut
that is a two-group problem. Its linear statistic is
`T_k = sum_{level <= k} y_i`, a cumulative sum over levels. Its covariance is
the Kronecker structure above reduced to one scalar times `Sigma_Y`:

    Cov(T_k) = N_k (n - N_k) / (n - 1) * Sigma_Y,   N_k = sum_{j <= k} n_j

So all `K - 1` cuts need only the `K x q` matrix of cumulative sums, the count
vector, and the single `q x q` matrix `Sigma_Y`. `R_MaximallySelectedTest`
seems to work this way already: it gives identical results from a
`varonly = TRUE` object, which has no `Covariance` slot, presumably using
`ExpectationX` and `CovarianceInfluence`. The full covariance is therefore
computed only to be discarded.

For the permutation distribution, the same reduction applies to each resample.
Permute the rows of `Y`, take cumulative sums over levels, and take the maximum
over cuts. That is `O(n q)` working memory per resample, so the `(K q) x B`
`PermutedLinearStatistic` matrix need not be stored. Only the `B` maximised
statistics are needed.

## Suggested fix

In order of increasing effort:

1. **Documentation / quick win.** Mention in `?doTest` (`maxselect`, `ordered`)
   or `?LinStatExpCov` that `varonly = TRUE` gives the same maxselect results
   and avoids the `(K q)^2` covariance. Alternatively, when `X` is a factor
   with many levels and only maxselect is wanted, skip the full covariance
   automatically. One way is an argument such as
   `LinStatExpCov(..., covariance = c("full", "variance", "none"))`, with
   `doTest(maxselect = TRUE)` documented as needing only the per-level
   quantities.
2. **Streaming permutation statistics for maxselect.** When `nresample > 0` and
   the test will be maxselect, compute the maximised statistic per resample
   with cumulative sums. Keep only the `B` scalars, not the `(K q) x B` matrix
   of permuted linear statistics. This makes memory `O(n q + B)`.
   `maxselect_cumsum()` in `reprex.R` shows the computation for the observed
   statistic, and it reproduces `doTest()`'s `TestStatistic` and `index`
   exactly:

   ```r
   maxselect_cumsum <- function(ix, Y, teststat, minbucket) {
     n <- NROW(Y)
     n_left <- tabulate(ix) |> cumsum()
     dev <- rowsum(Y, ix) |> apply(2, cumsum)
     dev <- dev - outer(n_left, colMeans(Y))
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
   ```

   This version uses `solve()` for brevity. libcoin's Moore-Penrose inverse
   would be the drop-in replacement when `Sigma_Y` is singular. Because
   `Cov(T_k)` is a scalar times `Sigma_Y`, the inverse is computed once, not
   once per cut.

## A separate, minor point: Monte Carlo p-values of 0

`doTest()` reports the Monte Carlo p-value as `b / B`, where `b` is the number
of resampled statistics at least as large as the observed one. Part 3 shows
`p.value = 0` with `B = 99`. The usual permutation convention,
`(b + 1) / (B + 1)` (Davison & Hinkley, 1997, Sec. 4.2; Phipson & Smyth, 2010),
never returns 0 and gives a valid test at finite `B`. Here it would give 0.01.
Downstream code that applies Bonferroni corrections or takes logs of p-values
has to special-case the 0. If changing the default is not an option, an
argument or a note in `?doTest` would help.

## A second p-value point: ties in the permutation distribution

With discrete scores (e.g. binary or Likert-type indicators), many resampled
statistics equal the observed one. In the ordered maxselect test
(`doTest(ordered = TRUE)`), libcoin appears to count only resampled
statistics *strictly greater* than the observed one, while coin, and
libcoin's own `maxselect = FALSE` path, count `>=`, so the Monte Carlo
p-value of the ordered maxselect test is too small (liberal). `ties.R`
(a few seconds, no semtree) shows it with n = 8 and a binary score whose
observed two-group statistic is 0:

```
libcoin 1.0.13 coin 1.4.6
observed statistic: 0
 exact P(T* >= t): 1
 exact P(T* >  t): 0.4857143
 libcoin doTest p: 0.48453
 coin pvalue:      1
```

libcoin agrees with the exact `P(T* > t)`; coin agrees with the exact
`P(T* >= t)`, which is the usual definition. Counting `>= t - eps` with a small tolerance would fix it.

Thank you for libcoin. It made adding conditional inference to semtree's
score tests very easy.
