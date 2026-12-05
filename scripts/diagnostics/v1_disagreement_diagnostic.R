library(jsonlite)
library(digest)
dir.create("diagnostics",showWarnings=FALSE)
x<-read.csv("recovered/decisions.csv",stringsAsFactors=FALSE)
stopifnot(nrow(x)==500L,!anyDuplicated(x$record_id),all(x$set=="fixed"),sum(x$human_decision=="include"&x$llm_decision=="exclude")==57L,sum(x$human_decision=="exclude"&x$llm_decision=="include")==6L)
z<-x[x$human_decision!=x$llm_decision,]
rows<-lapply(readLines("recovered/screening_results.jsonl",warn=FALSE,encoding="UTF-8"),fromJSON,simplifyVector=FALSE)
ids<-vapply(rows,function(q)q$record_id,character(1))
stopifnot(!anyDuplicated(ids),setequal(ids,x$record_id))
# Only print model-authored decision justifications, not original bibliographic text, titles, abstract text or identifiers.
# Remove any verbatim long quotations as a precaution for public logs.
clean<-function(t){
 t<-gsub("[\r\n\t]+"," ",t)
 t<-gsub('["“][^"”]{40,}["”]',"[long quotation omitted]",t,perl=TRUE)
 t
}
for(i in seq_len(nrow(z))){
 q<-rows[[match(z$record_id[i],ids)]]
 cat(sprintf("DISAGREEMENT %02d human=%s model=%s recovered_abstract=%s\n",i,z$human_decision[i],z$llm_decision[i],z$abstract_recovered[i]))
 for(v in q$votes){
  if(!isTRUE(v$technical_failure))cat("VOTE ",v$decision,": ",clean(v$justification),"\n",sep="")
 }
}
# Also retain restricted original record-linked diagnostic table in encrypted artifact.
write.csv(z,"recovered/disagreements.csv",row.names=FALSE)
cat("Verified disagreements:",nrow(z),"\n")
ledger<-fromJSON("recovered/cost_ledger.json")
cat("Cost ledger (conservative upper estimate USD):",ledger$estimated_cost_upper_usd,"\n")
cat("Cached fraction of all input tokens:",ledger$cached_fraction_all_input,"\n")
