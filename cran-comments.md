## Resubmission of an archived package

icd was archived on 2020-10-06 because check problems were not corrected in time.
Version 4.0.10 fixes those problems and passes `R CMD check --as-cran` on current R.
It also updates the bundled ICD-10-CM data to FY2026. NEWS.md lists the changes.

## Maintainer change

The maintainer changes from Jack O. Wasey <jack@jackwasey.com> to
James Braithwaite <braithwj@ohsu.edu>. Jack Wasey remains an author and the copyright holder.
He merged this release into the upstream repository (github.com/jackwasey/icd) and added me as a collaborator.

## Test environments

* Local Windows 11 x64, R 4.5.3 (ucrt), gcc 14.3.0
* GitHub Actions: ubuntu-latest (R devel, release, oldrel-1), macos-latest (R release),
  windows-latest (R release)
* win-builder: R-devel

## R CMD check results

0 errors | 0 warnings | 1 note

* checking CRAN incoming feasibility ... NOTE

  - "New submission / Package was archived on CRAN": expected; see above.

  - Possibly misspelled words in DESCRIPTION (R-devel only): AHRQ, Charlson, Deyo, Elixhauser,
    ICD, Quan, Walraven and comorbidities are medical terms and the names of comorbidity
    indices, all spelled correctly.

  - Possibly invalid URLs, all returning 403 Forbidden:
    gmcboard.vermont.gov, jamanetwork.com, stackoverflow.com (2), ustur.wsu.edu, pulitzer.org.
    These sites block automated requests. Each URL opens normally in a browser.
