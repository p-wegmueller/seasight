# rOpenSci pre-submission checklist

Last updated: 2026-12-01

## Technical checks

- [x] Packaging guide, author guide and Statistical Software Peer Review Guide
  reviewed for package-preparation purposes.
- [x] `statsgrade` value for submission: `bronze`.
- [x] Package license is MIT, a CRAN/OSI accepted license.
- [x] README includes development-version installation instructions.
- [x] README states package need, scope and target audience.
- [x] README links to contribution guidelines and the Code of Conduct.
- [x] Normal tests/examples do not require credentials, external services or
  playground resources.
- [x] The package does not interact with external services in normal use, so no
  third-party Terms of Service are implicated.
- [x] Intended publication route: CRAN.
- [x] Intended publication route: not Bioconductor.

## Checks to re-run immediately before submission

- [ ] `autotest::autotest_package(test = TRUE)`
- [ ] `srr::srr_stats_pre_submit()`
- [ ] `pkgcheck::pkgcheck(goodpractice = FALSE)`
- [ ] `devtools::test()`
- [ ] `devtools::check()`

## Static-analysis review

Reviewed on 2026-12-01 with Jarl 0.7.1 and checktor 0.2.0:

```sh
jarl check .
```

```r
checktor::checktor()
```

Jarl's straightforward simplifications were applied manually. Two unreferenced
internal helpers were removed. Two older report-builder definitions differed
from, and were overwritten by, the definitions in `R/zzz-report-ui.R` during
package loading. The active definitions were retained unchanged, including
their Easter, SEATS-switch and comparison-mode reporting. Every retained
namespace function has the same formals and body; four table/rationale fixtures
and two complete HTML reports matched byte for byte before and after removal.

The remaining 152 Jarl findings are intentional test cases:

- 151 uses of `seasight:::` access internal helpers without exporting them.
  The test that accesses an exported function now uses `seasight::`.
- One duplicated argument constructs a list with duplicate names to verify
  that invalid regressor input is rejected.

Jarl therefore still exits with status 1. These findings have not been
suppressed globally, and no Jarl findings remain in package code.

Checktor reports no findings at its default policy and robustness severities.
Its nine opinion-level findings were reviewed separately:

- Six temporary PNG paths are embedded and removed by
  `.image_uri_and_unlink()` during successful report generation. The existing
  report-UI test checks embedding and file removal.
- The temporary default output of `probe_case()` is intentionally retained:
  its documented return value is the report path for the caller to inspect.
- `SEATS` is part of the external software name `X-13ARIMA-SEATS`. Expanding
  that acronym in DESCRIPTION remains an optional metadata improvement.
- Removing `Tools for` from the package title is an optional metadata edit,
  deferred from this code cleanup.

Checktor's spelling and URL-liveness checks did not run. These results do not
replace the package checks and statistical-software checks listed above.

## Maintainer attestation

The maintainer should personally confirm in the submission form that they expect
to maintain the package for at least the required post-acceptance period and
agree to follow rOpenSci's Code of Conduct during review and maintenance.
