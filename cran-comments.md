# IRTC 1.1.3 (update from 1.1.2)

This corrective update addresses errors that can silently affect analyses.
In particular, scoring positional keys or options absent from the data could
award credit incorrectly after category recoding. The update also corrects
PCM and GPCM step signs and aligns priors, regression designs and reported
likelihoods with the fitted parameters. These issues motivate a prompt update.
NEWS.md describes which analyses need re-scoring, refitting or new exports.

The public R exports and their signatures are unchanged. Native routines
require registered symbols. The R wrappers already use them. No new package
dependencies have been added.

No reverse dependencies were listed in the CRAN source package index on
2026-12-29 (Depends, Imports, LinkingTo and Suggests).
