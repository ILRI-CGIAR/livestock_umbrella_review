# Standing project implementation rules

- Preserve all workflow artefacts, including intermediate results, provider responses where appropriate, decisions, patches, logs, manifests and validation results. Never rely solely on runner memory or end-of-run uploads.
- Before any production execution, implement durable incremental checkpoints in project-specific restricted Zenodo drafts and verify restart/recovery behaviour. Do not expose restricted research data in public GitHub artefacts or logs.
- Preserve prior valid checkpoints and final outputs; verify identifiers and checksums before reusing them. Resume from the last durable checkpoint rather than repeating completed calls. Keep technical failures distinguishable from substantive negative results.
- No arbitrary custom workflow or script runtime limits for production runs unless expressly authorised. GitHub-hosted runner platform limits still apply; make workflows resumable.
- Use R for data processing, GitHub Actions for orchestration, and no Git LFS. Keep the repository clean and remove temporary diagnostics after validated implementation. Do not change the source LivingEvidenceMap repository.
- Trigger workflows on behalf of the user; do not require the user to run them. Gate downstream execution until inputs and methodological configurations are approved.
