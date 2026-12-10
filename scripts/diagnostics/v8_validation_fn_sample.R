# Offline extraction of a deterministic random sample of 50 validation false negatives.
# Usage: Rscript scripts/diagnostics/v8_validation_fn_sample.R <decrypted conflict CSV> <output CSV>
args <- commandArgs(trailingOnly=TRUE)
stopifnot(length(args)==2L)
x <- read.csv(args[1], stringsAsFactors=FALSE, fileEncoding="UTF-8", check.names=FALSE, na.strings=NULL)
required <- c("record_id","title","abstract","journal","human_decision","llm_decision","justification","relevant_protocol")
stopifnot(all(required %in% names(x)), nrow(x)==406L, !anyDuplicated(x$record_id))
z <- x[x$human_decision=="include" & x$llm_decision=="exclude", required, drop=FALSE]
stopifnot(nrow(z)==174L, all(nzchar(z$title)), all(nzchar(z$justification)))
# Stable ordering makes the sample independent of archived row order.
z <- z[order(z$record_id, method="radix"), ,drop=FALSE]
set.seed(20261210, kind="Mersenne-Twister", normal.kind="Inversion", sample.kind="Rejection")
out <- z[sample.int(nrow(z),50L,replace=FALSE), ,drop=FALSE]
names(out)[names(out)=="llm_decision"] <- "model_decision"
names(out)[names(out)=="justification"] <- "model_justification"
out$adjudicated_decision <- ""
out$adjudication_notes <- ""
write.csv(out,args[2],row.names=FALSE,fileEncoding="UTF-8",na="")
v <- read.csv(args[2],stringsAsFactors=FALSE,fileEncoding="UTF-8",na.strings=NULL)
stopifnot(nrow(v)==50L,!anyDuplicated(v$record_id),all(v$human_decision=="include"),all(v$model_decision=="exclude"),identical(v$record_id,out$record_id))
cat("PASS: 50 unique randomly sampled false negatives from 174; seed 20261210. Missing abstracts:",sum(!nzchar(v$abstract)),"\n")
