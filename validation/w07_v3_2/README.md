# W07 v3.2 pilot reference reconciliation — 2026-12-13

This is a **reconciled candidate reference**, not a fully finalised independent gold standard. The original workbook was matched by DOI to the ten pilot IDs; human categories were normalised to the approved v3.2 labels. The recovered 12 December value-chain decisions for all ten pilots are preserved verbatim in categorical form. The 13 December adjudication CSV and earlier field decisions are incorporated separately. No raw PDF quotations, titles, reviewer names, abstracts, or objectives are included. 

`reference_candidate.csv` is the source of reference decisions. JSON arrays in cells preserve unordered category sets; [] means no selected category, ["NR"] means missing/not determinable where applicable. Blank cells mean no comparable reference. Original optional blanks and model NR are collapsed to no selected category for descriptive agreement only, not asserted absence. `comparison.csv` is a generated snapshot against extraction run 49083137286 / audit job 150984175868. 

Statuses: prior_adjudication_recovered (earlier decisions; not exhaustively rechecked under new criterion), results_based_correction_documented, original_human_retained_unadjudicated, pending, no_comparable_human_reference. Pending and unavailable cells are not used for the descriptive candidate subset. This subset is selected in part by disagreement resolution and **must not be interpreted as unbiased accuracy**. All ten prior value-chain decisions are scored separately, including Mahawan conditional on eligible geography. The results-based candidate still needs adjudication; do not call it final until pending decisions and eligibility are resolved. No new prompt/schema changes or API calls.

Summary (descriptive):

```json
{
  "raw": {
    "n": 170,
    "exact": 139,
    "tp": 188,
    "fp": 24,
    "fn": 24,
    "precision": 0.8867924528301887,
    "recall": 0.8867924528301887,
    "f1": 0.8867924528301887,
    "mean_jaccard": 0.8839215686274511
  },
  "prior_value_chain": {
    "n": 10,
    "exact": 4,
    "tp": 18,
    "fp": 3,
    "fn": 4,
    "precision": 0.8571428571428571,
    "recall": 0.8181818181818182,
    "f1": 0.8372093023255814,
    "mean_jaccard": 0.725
  },
  "candidate_descriptive": {
    "n": 144,
    "exact": 134,
    "tp": 136,
    "fp": 5,
    "fn": 7,
    "precision": 0.9645390070921985,
    "recall": 0.951048951048951,
    "f1": 0.9577464788732394,
    "mean_jaccard": 0.9621527777777779
  },
  "status_counts": {
    "original_human_retained_unadjudicated": 115,
    "no_comparable_human_reference": 60,
    "prior_adjudication_recovered": 25,
    "results_based_correction_documented": 4,
    "pending": 26
  }
}
```
