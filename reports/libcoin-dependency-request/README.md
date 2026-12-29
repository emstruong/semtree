# Draft request to the libcoin maintainer

This folder holds a **draft** email to Torsten Hothorn, maintainer of coin and
libcoin. It has not been sent. It asks whether semtree may list libcoin in
`Suggests` or `Imports`, although libcoin's CRAN page says it "must not be
used by end-users". The permutation score tests in our semtree pull request
use `libcoin::LinStatExpCov()` and `libcoin::doTest()` directly.

- `email.md`: the draft. Replace `[Your name]` before sending, and attach
  `reprex.R` and `reprex.out`.
- `reprex.R`: self-contained comparison of libcoin and coin on simulated
  score matrices. It needs only libcoin and coin, not semtree.
- `reprex.out`: output of one run, with `sessionInfo()`.

Run it from this folder with

    Rscript reprex.R > reprex.out 2>&1

It takes about 3-4 minutes and peaks at about 1.7 GB. Peak memory is read
from `/proc/self/status`, so the timing part works on Linux only. The Monte
Carlo p-value points the email refers to are in `../libcoin-memory/`; send
that note too, before or together with this email.
