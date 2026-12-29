**To:** Torsten Hothorn (maintainer of coin and libcoin)

**Subject:** May semtree depend on libcoin? Maximally selected per-cut quadratic tests for SEM trees

Dear Professor Hothorn,

We are contributors preparing a pull request to semtree, the structural
equation model trees package by Brandmaier et al. The pull request adds Monte
Carlo permutation versions of the score-based split tests of Arnold, Voelkle
and Brandmaier (2021). We permute the case-wise scores of the fitted node
model against the candidate covariate, so no model is refitted. For numeric
and ordered covariates the statistic is the maximum over admissible cut points
of the per-cut quadratic (or maximum-type) statistic. For unordered factors it
is one joint K-sample test over all levels.

libcoin does exactly this: `LinStatExpCov()` on integer codes of the covariate
followed by `doTest(ordered = TRUE)`, and `doTest(maxselect = FALSE)` for
factors. We could not get the same tests from coin's user interface. The
attached `reprex.R` (output in `reprex.out`, about 3 minutes, no semtree
needed) shows the differences on simulated score matrices:

1. **Metric covariate, quadratic statistic** (n = 200, q = 6, 161 admissible
   cuts). `doTest(ordered = TRUE, teststat = "quadratic")` returns 10.99, the
   maximum of the per-cut quadratic statistics computed by hand.
   `coin::maxstat_test(teststat = "quadratic")` returns 980.44. This equals
   one joint quadratic form over all 161 cut indicators (asymptotic df = 966 =
   161 x 6). coin also picks its "best" cut by the largest standardized
   statistic (0.821), not by the per-cut quadratic statistic (0.766).
2. **Ordered factor, quadratic statistic** (5 levels, n = 300). libcoin gives
   16.89, the largest of the four ordered-cut statistics. coin's
   `maxstat_test` gives 26.29, one joint quadratic form over the four
   ordered-cut indicators. These span the same space as the five level
   dummies, so the statistic equals the unordered 5-sample
   `independence_test`, and the ordering has no effect on it.
3. **Maximum statistic, where both compute the same test** (q = 6,
   B = 9999). Statistic, cut point and p-value are identical for the same
   seed. coin takes 27.8 s at n = 500 and 128 s at n = 1000. libcoin takes
   1.1 s and 3.6 s. Peak memory is 705 and 1415 MB for coin, 470 and 802 MB
   for libcoin. In a separate run, coin took about 246 s at n = 2000.
4. **`varonly = TRUE`** gives the same results for the ordered maxselect
   test. At n = 2000 it lowers time from 7.3 to 4.1 s and peak memory from
   1672 to 1122 MB.

We are hesitant because the CRAN page of libcoin says that the package "must
not be used by end-users" and that coin implements all user interfaces. On
CRAN it is used only by your own packages (partykit, coin, inum and trtf).
So our questions are:

- Would you be comfortable with semtree listing libcoin in `Suggests` (or
  `Imports`) and calling `LinStatExpCov()` and `doTest()` directly?
- Is this interface, including the `ordered`, `maxselect`, `minbucket` and
  `varonly` arguments and the `TestStatistic`, `p.value` and `index`
  elements, stable enough to rely on, or are changes planned?
- Alternatively, would you consider exposing these tests through coin, for
  example a per-cut maximally selected quadratic statistic in `maxstat_test()`
  that respects the order of ordered factors? We would then gladly use coin
  instead.

If we use libcoin, we will cite it (`citation("libcoin")`) in the semtree
documentation and in the help page of the new tests, and note in the code
that the tests are computed by libcoin. If you would rather we did not
depend on libcoin, we would use coin and offer only the maximum-type
statistic for numeric and ordered covariates, or compute the cumulative-sum
statistics ourselves in R.

Separately, we noted two smaller points about libcoin's Monte Carlo p-value:
it is b / B, so it can be 0, and in the ordered maxselect test resampled
statistics are counted only if strictly greater than the observed one
(`maxselect = FALSE` and coin count ties). They are written up, with a
reprex, in a separate note on the memory use of the ordered maxselect test,
which we are sending separately, so we do not repeat them here.

Thank you for coin and libcoin, and for your time.

Kind regards,

[Your name]
