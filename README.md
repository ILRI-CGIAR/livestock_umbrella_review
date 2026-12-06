# Livestock Umbrella Review

R-based review pipeline. W00 completed externally; W01–W03 bypassed except the approved abstract-recovery and reversible enrichment work. Source deposit: https://doi.org/10.5281/zenodo.24831607 (restricted draft).

## Approved workflow architecture

| Workflow | Scope |
| --- | --- |
| W04 | Title-and-abstract screening: prompt development, independent validation and production screening |
| W05 | Full-text retrieval, including available supplementary materials |
| W06 | Full-text eligibility screening, with exclusion reasons |
| W07 | Descriptive review-level data extraction using the supplied codebook; no extraction of study findings |
| W08 | Final evidence database, reporting and dashboard |

The above architecture supersedes the earlier W05–W16 plan. Preserve previous workflow code, artifacts and provenance.

Production processing in W04–W07 is restricted to the previously unscreened 80%. The manually processed 20% remains authoritative at every stage. Its records may be used for approved methodological development and validation only; model decisions or extractions must never replace human data. W08 integrates authoritative human outputs with validated automated outputs.

W07 uses the existing corpus identifier as workID, exact codebook field/category labels, explicit mandatory-field flags, NR for unreported information, ISO alpha-3 country identifiers with the documented XKX exception for Kosovo, and the codebook's regional groupings. Code only eligible LMIC evidence for substantive evidence characteristics. Review-wide bibliographic and methodological characteristics are coded at review level. Supporting quotations and source locations are retained as restricted provenance; quotation matching is diagnostic rather than an extraction acceptance gate. The initial extraction design is single-pass, subject to benchmark validation. No paid extraction runs before approval of the benchmark and budget.

No Git LFS or scheduled runs. Preserve restricted record-level outputs and mandatory GitHub Actions artifacts according to AGENTS.md.
