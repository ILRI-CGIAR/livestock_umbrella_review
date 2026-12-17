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

The above architecture is the canonical numbering for future implementation. Earlier discussion labels W11 (retrieval), W12 (full-text screening), W13 (extraction), and W14 (extraction validation) correspond to W05, W06, W07, and a validation substage of W07 respectively. Existing files, workflow names, run IDs and provenance using older labels are retained; do not rename or rerun them merely to align numbering.

W04 production uses the frozen V8 model decisions consistently across the entire 41,641-record corpus, including the two human reference blocks; original human decisions remain immutable reference data and do not override W04 model decisions. The previous 80%-only W04 restriction is superseded by the approved full-corpus rollout (10 December 2026). Downstream full-text processing is designed to use the same eligibility and extraction procedure across the evidence base, subject to explicit validation and production approval; the final treatment of previously extracted human data must be confirmed before production integration. Never overwrite original human decisions or extractions. W08 integrates approved final outputs with preserved provenance.

The authoritative downstream design is [the full-text screening and extraction plan](docs/full_text_screening_extraction_plan.md). It specifies deterministic date filtering before retrieval, selective multimodal inputs subject to testing, independent verification of initial exclusions, conditional eligibility confirmation during extraction, and targeted post-extraction adjudication. See [standing implementation rules](AGENTS.md) for stage-specific authorisation and budget controls.

W07 uses the existing corpus identifier as workID, exact codebook field/category labels, explicit mandatory-field flags, NR for unreported information, ISO alpha-3 country identifiers with the documented XKX exception for Kosovo, and the codebook's regional groupings. Code only eligible LMIC evidence for substantive evidence characteristics. Review-wide bibliographic and methodological characteristics are coded at review level. Supporting quotations and source locations are retained as restricted provenance; quotation matching is diagnostic rather than an extraction acceptance gate. The planned extraction design is single-pass with independent eligibility confirmation, conditional extraction and subsequent validation/adjudication, subject to benchmark validation. No paid extraction runs before approval of the benchmark and budget.

No Git LFS or scheduled runs. Preserve restricted record-level outputs and mandatory GitHub Actions artifacts according to AGENTS.md.

## Optional standalone supplementary retrieval (W05 sidecar)

The [portable DOI retrieval module](supplementary_retrieval/README.md) is independent of the screening workflows. See its [implementation manifest](supplementary_retrieval/MANIFEST.json), CLI and manually dispatched supplementary retrieval workflow. Production execution requires approval; downloaded files and record-level audit are retained in encrypted checkpoints, not committed to Git.
