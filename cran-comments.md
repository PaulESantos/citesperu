## Update to 0.2.0 (draft; not submitted)

This is an update to citesperu 0.1.0, published on CRAN on 2026-10-08.

* Adds the MINAM 2026 fauna checklist (577 species, 17 variables).
* Changes the default fauna reference from 2023 to 2026; flora remains at
  2018. Historical editions remain available through `edition`.
* Documents edition precedence, source provenance and conservative boolean
  results, with executable examples comparing the 2023 and 2026 editions.
* Corrects the threatened-category example to select CR, EN and VU, and
  clarifies that CITES listings differ from national threat categories.

## Validation

Local validation date: 2026-12-03 (America/Lima).
Environment: Windows 11 x64, R 4.6.1 (ucrt).

* testthat: 134 passing expectations; 0 failures, 0 warnings, 0 skips.
* The packaged 2026 dataset matches all 577 rows and 17 columns of the
  retained source workbook after the documented normalization. Counts by
  class and appendix agree with its independent summary sheet.
* README and both vignettes rendered with evaluated examples.
* R CMD check --as-cran: 0 errors, 0 warnings, 0 notes (Status: OK).
  Includes examples, tests, vignette rebuilds and PDF/HTML manuals.

## Pending before submission

* Confirm the official 2026 publication and the redistribution terms for
  the MINAM data. The retained local workbook has a documented SHA-256,
  but its Gob.pe publication page could not be retrieved in this review.
* Obtain current R-devel / win-builder and a second-platform check result
  for this version. Previous 0.1.0 check results are not asserted here.
* Reassess reverse dependencies immediately before submission; this review
  does not establish that there are none.

The software license remains MIT + file LICENSE. This draft does not
assert a license grant for third-party MINAM publications.
