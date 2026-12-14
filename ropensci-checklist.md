# rOpenSci software review of projr

[Issue \#1252](https://github.com/SATVILab/projr/issues/1252) tracks the
inquiry, candidate evidence and review. No candidate or results are
assumed here. CRAN has a [separate
checklist](https://satvilab.github.io/cran-comments.md). The [author
guide](https://devguide.ropensci.org/softwarereview_author.html)
recommends seeking software review before CRAN publication. Avoid
concurrent review at another venue.

## Pre-submission inquiry

Use the [current inquiry
form](https://github.com/ropensci/software-review/issues/new?template=B-submit-a-presubmission-inquiry.md).
Keep its bot markers, fill in the authors and repository, and paste the
complete candidate DESCRIPTION. Adapt the following draft after checking
the [scope and overlap
policy](https://devguide.ropensci.org/softwarereview_policies.html).

**Workflow automation and version control.** Would projr fit these
categories? It runs an existing analysis and records which inputs,
results and reports belong to each project version. Researchers
revisiting a published figure can restore the exact input files, rerun
the analysis and compare the results.

**Overlap.** A project can use targets to update individual tasks and
renv to restore its R library. workflowr publishes versioned analysis
websites, DVC tracks data and models, and orderly records dependencies
between analyses. projr gives a whole checkout a build version. The same
version identifies the files to retrieve from an archive and the hashes
to check when repeating the analysis. Authors can keep their scripts and
file layout.

**Data and consent.** A build can change files, run user code, push Git
commits and archive data. An interactive build asks for checkout
approval once. Unattended runs need saved approval or the explicit
project root. [Path rules](https://satvilab.github.io/R/path-allow.R)
separately govern configured directories during setup, restore, fetch
and cleanup. Archives can be local, GitHub Releases, S3-compatible
storage, Hugging Face or Zenodo drafts. Teams must check permission to
share the selected files and who can read the archive. The package
cannot determine whether research data are safe to publish.

**Review scope.** The package has over 100 exports, native file
operations and several remote backends. Would a local build, restore and
reproduction using synthetic data, with offline fixtures for remote
behaviour and separate evidence for live services, be a useful focus for
review?

**Generative AI.** Codex assisted with the review checklist, inquiry
draft, documentation examples and check workflow. The repository
includes [agent instructions](https://satvilab.github.io/AGENTS.md).
Before sending either form, describe other uses in the submitted code,
tests and documentation, link the relevant changes and explain the
authors’ own work. The authors must review generated material themselves
before affirming that review in the [AI
disclosure](https://ropensci.org/blog/2026/02/26/ropensci-ai-policy/).

## Full submission after a positive scope decision

Use a tested 0.x version. Record the inquiry link, version, commit and
repository or review branch URL in the [submission
form](https://github.com/ropensci/software-review/issues/new?template=A-submit-software-for-review.md).

Review the [packaging
guide](https://devguide.ropensci.org/pkg_building.html). Check
DESCRIPTION authors, licence, optional tools and dependencies against
[bundled code credits](https://satvilab.github.io/inst/COPYRIGHTS) and
the release citations. Confirm service terms, data handling and
redistribution rights.

Check the [README](https://satvilab.github.io/README.md) installation
steps, comparison and use case, the [worked
example](https://satvilab.github.io/vignettes/get-started.Rmd), package
help, argument defaults, return values and examples for each exported
topic. Regenerate help, run
[`pkgdown::check_pkgdown()`](https://pkgdown.r-lib.org/reference/check_pkgdown.html)
and inspect the site. Explain skipped examples with the [CRAN
notes](https://satvilab.github.io/cran-comments.md).

Run [pkgcheck](https://satvilab.github.io/projr/workflows/pkgcheck.yaml)
on the candidate. Resolve any required failures, review goodpractice
suggestions and explain exceptions. Check
[CI](https://satvilab.github.io/projr/test-strategy.md) for that commit
separately. The report can include recent push results from other
commits.

Link the [coverage
run](https://satvilab.github.io/projr/workflows/test-coverage.yaml) and
report the percentage and untested paths. Add tests or explain gaps
below 75%. Ordinary checks mock hosted services. [Local and S3
fixtures](https://satvilab.github.io/projr/live-remotes.md) need no
hosted credentials. Live Hugging Face writes need a scratch dataset and
token, Zenodo needs a Sandbox token, and live GitHub release writes need
a [dedicated fixture
repository](https://satvilab.github.io/projr/live-release-fixture.md).
Report which actually ran, the commit tested and any skipped checks.

Confirm the [contribution
guide](https://satvilab.github.io/CONTRIBUTING.md), [code of
conduct](https://satvilab.github.io/CODE_OF_CONDUCT.md), issue templates
and [NEWS](https://satvilab.github.io/NEWS.md) match the candidate.
Confirm the API is stable enough to review, availability for responses,
a two-year maintenance plan or successor, and the author’s agreement to
rOpenSci’s code of conduct.

Submit only after maintainer approval. Track findings separately,
respond with links to changes and NEWS, and deprecate changed interfaces
across releases. A 1.0.0 decision is separate.
