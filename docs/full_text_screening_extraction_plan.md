# Full-text screening and extraction: agreed methodological plan

**Date:** 10 December 2026  
**Status:** Design agreed in discussion; implementation, validation and production authorisation remain separate gates.  
**Basis:** Livestock Umbrella Review Protocol (30 July 2026), frozen W04 title/abstract prompt V8 (`user_input/workflow04_screening_prompt_v8.txt`), draft full-text prompt V1, and previous selective multimodal extraction experiments.

## 1. Scope and workflow crosswalk

W04 uses canonical model decisions across the entire corpus regardless of previous human decisions, as explicitly approved on 10 December 2026. The downstream design likewise aims for consistent eligibility and extraction procedures across the evidence base, subject to validation and production approval. Preserve original human decisions and extractions unchanged; confirm how existing human extractions will enter the final integrated dataset before production. Keep source records, original decisions, derived decisions and provenance separately.

Canonical numbering follows the README: W05 retrieval/date prefilter, W06 full-text screening, W07 extraction and post-extraction validation, W08 reporting. Earlier discussion labels W11–W14 correspond respectively to W05, W06, W07 and the W07 validation substage. Existing legacy names (including the W12 reference audit) remain unchanged. The updated AGENTS.md defines stage-specific execution controls: W04 frozen V8, standard Responses API, best-two-of-three and US$35 cumulative ceiling; downstream asymmetric screening, US$250 provisional planning envelope, and API/execution approval still required. W04 restrictions do not automatically apply downstream.

## 2. Sequential processing and asymmetric screening

1. **Date prefilter (R):** before retrieval, exclude only records reliably published before 2006. Preserve evidence of the date and exclusion reason; missing/conflicting dates continue for assessment. Retain date criterion in the model prompt as a safeguard.
2. **Retrieval/preparation:** obtain correctly matched PDFs and available supplementary materials; verify identity, completeness and readability. Store page-labelled parsed text and reusable selected page images. Prioritise flow diagrams, study-characteristic tables, maps, geographical results, search methods and poorly parsed pages. Text-only, selective multimodal and whole-document inputs will be compared before locking the input strategy. Missing full texts are retrieval failures, not substantive exclusions.
3. **Initial full-text screening:** independent GPT-6 Luna call using approved full-text prompt. Include, exclude or unresolved; one principal exclusion reason; criterion-specific evidence and source locations; broad purported outcome tags for included and mixed/unknown-context reviews; relevant protocol flag.
4. **Verify every initial substantive exclusion:** independent second call with the same prompt, without first decision, justification or evidence. Two exclusions normally establish exclusion; reconcile differing reasons using evidence and the ordered criteria (targeted reassessment if necessary). Either inclusion routes to extraction, including second-pass recoveries. Unresolved/technical failures route to recovery, never count as exclusion votes. No universal third vote. Preserve both votes and flags.
5. **Conditional extraction:** all screening inclusions enter the same workflow. Independently reassess eligibility before detailed extraction using the locked screening criteria, without prior decisions. If ineligible, return reason and supporting evidence, not forced extraction fields. If eligible, extract descriptive review-level data using the approved canonical codebook (including separate protocol-registration and study-validity-assessment fields); no extraction of effect direction or findings. Reuse prepared inputs; test prompt/document caching. Avoid inventing data for empty reviews.
6. **Post-extraction validation:** validate schema, answer-specific evidence, eligibility-relevant fields and internal consistency. Check study type and mandatory systematic methods, geography and separability, livestock phenomenon, purported outcome, date and language. Missing/unmatched evidence is not automatically proof of ineligibility. Resolve screening–extraction disagreements and failed eligibility checks by targeted correction/adjudication; remove articles only when substantive ineligibility is confirmed. Record final exclusion reason and stage, preserving earlier decisions. Final includes proceed to reporting; protocol candidates and otherwise-eligible mixed/unknown geography records form separate supplementary outputs.

## 3. Eligibility and coding principles

Full-text V1 derives from frozen abstract V8 and the protocol; it must be approved, versioned and tested before inference. Ordered criteria: publication date, language (English/French/Spanish), study type, phenomenon, outcome, geography. First demonstrably failed criterion is principal exclusion reason; geography last ensures mixed/unknown-context exclusions otherwise qualify. Systematic methods require (A) protocol reference, PRISMA/ROSES or review flow diagram AND (B) explicit search strings and eligibility criteria. No additional critical appraisal gate. Completed empty reviews eligible on intended scope. Fixed V8 131-country list; mixed HIC/LMIC evidence must be distinguishable, not necessarily separately pooled; study-level mapping may suffice if it links relevant evidence to geography. Explicit LMIC-only scope without named countries may qualify. Preserve V8 thematic interpretations, with demonstrable rather than merely plausible full-text relevance. Code all four applicable broad purported outcome domains from review scope, not findings, with answer-specific evidence; detailed subcategories deferred to extraction. Distinguish wrong context, mixed/unknown context and technical unassessability.

## 4. Development and independent validation

First human 10% reference deposit: https://doi.org/10.5281/zenodo.25060956. Audit run 48587516437 found two RIS files of 269 and 689 records (958 total; inferred 28.08% inclusions, 71.92% exclusions). Verify file identities, identifiers, overlap, exclusion reasons and PDF availability before allocation; report retrieval bias. Second 10% (~610 inclusions across both blocks, not evenly assumed) remains untouched until prompt and architecture are locked.

Provisional proportional allocation (subject to matching): fixed 192 (54 included/138 excluded); six disjoint rotating sets of 96 each (27/69); reserve 190 (53/137). Use reproducible seed, stratify by decision and where available exclusion reason/outcome/language; no replacement. V1 fixed only; subsequent versions fixed plus fresh rotating set if needed. Do not consume sets just because seven revisions are possible.

Use identical fixed records to compare input strategies and independent votes, simulate exclusion verification versus best-two-of-three, and test conditional extraction and post-validation. Measure sensitivity, specificity, balanced accuracy, precision, F1, kappa, exclusion-reason confusion matrix, outcome-domain agreement, supporting-evidence grounding, technical failures, error correlation, recovery rates and total end-to-end costs. Separate adjudicated from original human labels. Report performance against original reference and any adjudicated reference separately; do not treat development as independent validation. Freeze prompt, schema, input preparation, voting and adjudication rules before independent second-block assessment.

## 5. Provisional inference budget (USD)

Planning benchmark from prior extraction trials: parsed text $0.00361/call, selective multimodal $0.00705/call, full multimodal $0.00959/call. Not measured screening prices. Assumptions: initial inclusion p=0.2808, recovery r=0.05 of initial exclusions. For N retrieved texts after date filtering, screening calls N*(2-p), extraction calls N*(p+(1-p)*r). Costs use respective per-call rates; extra adjudication and recovery not included in base estimate.

| Activity | N=9,000 | N=12,000 |
|---|---:|---:|
| Initial screening | 63.45 | 84.60 |
| Verify initial exclusions | 45.63 | 60.84 |
| Conditional extraction | 20.10 | 26.80 |
| Total | 129.18 | 172.24 |
| With 15% contingency | 148.56 | 198.08 |

Agreed provisional overall planning envelope **$250**, separate from W04: $25 screening development/validation, $25 extraction refinement/validation, $175 production screening/extraction, $25 adjudication/contingency. This is not a measured cost or permission to launch unvalidated production. Re-estimate after pilot using actual input/output/image tokens, cache utilisation, document lengths, retry and adjudication rates. Obtain approval for final execution configuration and spending; retain conservative reservations and hard budget checks. Test standard API versus Batch/caching economics subject to explicit approval of API choice. No assumed cache savings in authorisation.

## 6. Implementation and reporting safeguards

R only for processing; GitHub Actions orchestration; reuse approved baseline code where applicable. Check dependencies and syntax, test normal and edge cases, preserve stable IDs and immutable source metadata, maintain prompt/schema/version checksums, checkpoint incrementally and resume without repeating paid requests. Record cumulative spend and outstanding reservations. Mandatory Actions artifacts even on failure; durable restricted archives for record-level data, raw inputs/responses, quotations and PDFs; publish aggregate statistics only, no restricted text or credentials. Reconcile archive retention and persistent storage before scale-up.

Report ROSES counts, date exclusions, retrieval failures, initial and verification screening outcomes, extraction-stage exclusions and final inclusion counts without double counting. Document deviations from protocol (AI-assisted rather than single human full-text screening after consistency checks; full-corpus title/abstract screening rather than sequential 10% end-to-end blocks). Preserve original human decisions and report validation limitations.

**Next gate:** verify reference RIS labels and PDF coverage, allocate reproducible development sets, obtain approval of full-text V1 and structured schema and run a costed pilot. No production full-text inference is launched by this document.

## 7. Full-text retrieval intake: external deduplication (10 December 2026)

User-reported PDF retrieval tool intake, based on the final V8 title/abstract inclusion RIS (restricted Zenodo draft 25072271; export run 48655567926):

| Quantity | Records |
|---|---:|
| Final V8 title/abstract inclusions | 12,442 |
| Unique records identified by retrieval tool | 12,070 |
| Records removed as duplicates by retrieval tool | 372 (2.99% of inclusions) |

The retrieval tool is automatically downloading PDFs for the 12,070 unique records. These counts are user-reported, not independently reproduced. The exact duplicate identities, grouping/matching rules, survivor identifiers, and retrieval success counts are not yet available. Obtain the tool's deduplication/export manifest and reconcile it against the canonical V8 inclusion identifiers before treating these as verified bibliographic duplicates or finalising ROSES counts. Preserve all original V8 decisions and source records; do not count the 372 as full-text eligibility exclusions or missing PDFs. Distinguish duplicate removal from subsequent date filtering and retrieval failures; ensure no double counting and reconcile date-prefilter ordering against the actual external retrieval process. Use the 12,070 as a provisional unique retrieval denominator, not as the number of PDFs obtained.
