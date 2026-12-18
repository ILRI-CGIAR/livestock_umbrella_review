# DOI supplementary retrieval (suppretrieval)

An independent, package-ready R component for the optional W05 supplementary retrieval sidecar. Lifts into any repository as a single folder; no source bibliography, screening decisions, models, or project paths are built in. No filenames needed. Does not alter existing full-text workflows.

## Use locally

```r
install.packages(c("httr2","jsonlite","xml2","digest"))
install.packages("supplementary_retrieval", repos=NULL, type="source")
library(suppretrieval)
supp_retrieve("10.1371/journal.pone.0268903", output_dir="outputs/supplements")
supp_batch(c("10.1371/journal.pone.0268903"), output_dir="outputs/supplements")
```

Or without package installation:
```sh
Rscript supplementary_retrieval/run.R --input dois.csv --output outputs/supplements --workers 4
Rscript supplementary_retrieval/run.R --doi 10.1371/journal.pone.0268903 --output outputs/supplements
```
Input is newline text or CSV with a case-insensitive DOI column. Source is immutable; normalized DOIs are deduplicated. Attach to other metadata using DOI. Pass `--retry` to repeat unresolved routes; valid prior payloads are reused after checksums. `--pdf-dir` is optional; name local PDFs as SHA256(normalised DOI). `pdftotext` required for that route. Optional credentials: SCOPUS_API_TOKEN, SCOPUS_INSTTOKEN, SUPP_CONTACT_EMAIL. Only Elsevier gets Elsevier headers; no automatic authentication bypass.

## Discovery and interpretation

All applicable routes run; direct DOI relation only, not fuzzy title associations. Europe PMC exact DOI match and JATS supplementary links; archive members retained only with explicit XML filename or supplementary naming cue. Figshare exact resource DOI, DataCite exact IsSupplementTo reverse relation, Crossref forward relation, linked Zenodo/Dryad deposits, authorised Elsevier object metadata, generic publisher file link parsing, and optional local PDF links. Publisher rules are heuristics; unrecognised formats/unsupported repositories remain unresolved. `suppdata` is deliberately not required: prior comparison showed one verified success of 30 and no additional filename-based success. Publisher rules identify PLOS supporting-information IDs (exclude primary figures/tables), Cambridge supNNN, Wiley downloadSupplement links, PeerJ supplemental record links, Springer MOESM including explicit HTML supplements, JOGH sNNN, OUP supplementary-data, and Elsevier mmc attachments. V3 requires structured standalone supplemental HTML filenames and rejects article-page metadata, uses DOI-verified Crossref/Europe PMC alternate article locations (plus Wiley DOI full/abstract routes), recognises Brill supplemental and Silverchair attachment links and data attributes, and uses exact JATS filenames for PMC individual-file fallback. Publisher access restrictions may still prevent discovery/download; no signed links are fabricated or access controls bypassed. Elsevier text wrappers and payload/filename mismatches are rejected. ZIP containers record their member names and counts without executing or extracting them.

Candidate-level evidence and downloadable content are kept private. Only validated non-empty, recognised bytes retained; ZIP office files and archive members are validated conservatively; not a malware scan. Treat downloaded files as untrusted and never execute macros. SHA256 deduplicates per DOI. HTTP errors, invalid types, unsupported relationships and missing credentials do not prove absence. `retrieved_all_identified` means all observed candidates, NOT guaranteed complete supplementation. `none_found` is not proof of absence. `retrieved_with_unresolved_routes`, `identified_not_retrieved`, `unable_to_assess`, `technical_failure` are distinct.

## Manifest / resumption

MANIFEST.json describes package implementation status. Run-level progress.json is updated at each worker group (counts only). Private records/<doi SHA256>/attempt-*.json checkpoints record configuration fingerprint, candidates, diagnostics, downloads and hashes incrementally during each DOI; runs/<run-id>/input.json and results.json preserve input and output. Completed records are skipped only when DOI, config fingerprint and every saved file checksum match; --retry repeats discovery, and previously verified files with the same configuration fingerprint are reused. Keep previous attempt manifests. Outputs must remain outside Git. Copy the entire directory or restore encrypted Actions checkpoint to resume. Per-request timeouts, retries and configurable maximum file bytes are resource bounds, not a production run time limit.

## GitHub Actions

The separate manually dispatched workflow accepts **public DOIs only** in its DOI input, or a repository path containing a public DOI list; use local CLI for sensitive input. It uploads a public aggregate manifest and encrypted private checkpoint, including files and audit. It requires SUPPLEMENTARY_ARCHIVE_KEY (or existing ZENODO_ACCESS_TOKEN as the encryption passphrase); never publish unencrypted source files. Supply previous run ID + exact artifact name to resume. No production corpus is automatically triggered. No paid service or LLM. Workflow writes outputs under outputs/ (ignored); artifacts retain 90 days. No temporary test scripts are part of the module.

## Implementation provenance
Adapted checksum/config fingerprint/restricted artifact principles from LivingEvidenceMap main tree 28a58ab3ee0cbbbf677f983225237224ba8117f1, scripts/updater/workflow_02_resume_checkpoints.R and workflow_02_archive_lean_checkpoint_to_zenodo.R. No supplement-specific predecessor was present; adapters implement documented APIs. API docs: https://europepmc.org/RestfulWebService ; https://docs.figshare.com/v2/ ; https://api.crossref.org/swagger-ui/index.html ; https://support.datacite.org/docs/rest-api ; https://dev.elsevier.com/tecdoc_retrieval_request.html ; https://developers.zenodo.org/ ; https://github.com/datadryad/dryad-app/tree/main/documentation/apis .
