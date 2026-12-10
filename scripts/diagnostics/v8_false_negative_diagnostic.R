# Recover archived V8 decisions, no inference or external requests.
library(jsonlite)
dir.create("diagnostics",showWarnings=FALSE)
x<-read.csv("recovered/decisions.csv",stringsAsFactors=FALSE)
p<-read.csv("recovered/fixed_v7_v8_comparison.csv",stringsAsFactors=FALSE)
stopifnot(nrow(x)==1000L,!anyDuplicated(x$record_id),!anyNA(x$llm_decision),sum(x$set=="fixed")==500L,sum(x$set=="rotating_7")==500L,nrow(p)==500L)
z<-x[x$human_decision=="include"&x$llm_decision=="exclude",]
stopifnot(nrow(z)==16L,sum(z$set=="fixed")==8L,sum(z$set=="rotating_7")==8L)
# Use original archived model-generated justifications. No titles, abstracts,
# record IDs or metadata are included in the public diagnostic output.
# Remove verbatim source quotations and long exact source spans before export.
reqs<-lapply(readLines("recovered/initial_votes_requests.jsonl",warn=FALSE,encoding="UTF-8"),fromJSON,simplifyVector=FALSE)
rid<-vapply(reqs,function(q)sub("_enriched_[12]$","",q$custom_id),character(1))
stopifnot(length(reqs)==2000L,all(table(rid)==2L),setequal(rid,x$record_id))
clean<-function(j,d){
 j<-gsub("https?://[^[:space:]]+|10\\.[0-9]{4,9}/[^[:space:]]+","[identifier removed]",j,perl=TRUE)
 j<-gsub('“[^”]+”|‘[^’]+’|"[^"]+"',"[quotation removed]",j,perl=TRUE)
 # Long exact source sequences are not needed to understand the model's grounds.
 norm<-function(t)strsplit(tolower(gsub("[^[:alnum:]']+"," ",t)), " +")[[1]]
 src<-unlist(lapply(c(d$title,d$abstract),norm),use.names=FALSE)
 if(length(src)>=8L){
  phrases<-unique(vapply(seq_len(length(src)-7L),function(k)paste(src[k:(k+7L)],collapse=" "),character(1)))
  w<-gregexpr("[[:alnum:]']+",j,perl=TRUE)[[1]]
  if(w[1]>0&&length(w)>=8L){
   ends<-w+attr(w,"match.length")-1L
   jw<-tolower(substring(j,w,ends))
   mask<-rep(FALSE,length(w))
   for(k in seq_len(length(w)-7L))if(paste(jw[k:(k+7L)],collapse=" ") %in% phrases)mask[k:(k+7L)]<-TRUE
   if(any(mask)){
    rr<-rle(mask);end<-cumsum(rr$lengths);start<-end-rr$lengths+1L
    for(k in rev(which(rr$values)))j<-paste0(substr(j,1L,w[start[k]]-1L),"[source wording removed]",substr(j,ends[end[k]]+1L,nchar(j)))
   }
  }
 }
 gsub("[\r\n\t]+"," ",j)
}
out<-data.frame(case=sprintf("FN%02d",seq_len(nrow(z))),sample=z$set,model_exclusion_justification=character(nrow(z)),stringsAsFactors=FALSE)
for(i in seq_len(nrow(z))){
 q<-reqs[[match(z$record_id[i],rid)]]
 d<-fromJSON(q$body$input[[2]]$content[[1]]$text)
 out$model_exclusion_justification[i]<-clean(z$justification[i],d)
}
stopifnot(all(nzchar(out$model_exclusion_justification)))
write.csv(out,"diagnostics/v8_false_negative_justifications.csv",row.names=FALSE,fileEncoding="UTF-8")
# Lexical indicators supplement case-by-case interpretation; they are not adjudications.
patterns<-c(methods="systematic|review method|meta.analysis|evidence.gathering|synthesis|primary research|primary study", livestock="livestock|terrestrial|animal.source|pastoral", outcomes="outcome|nutrition|food security|livelihood|productivity|health|disease|soil|environment", geography="geograph|eligible countr|lmic|high.income|country|countries", equine="equin|horse|donkey|mule", laboratory="in vitro|laboratory|embryo|cell culture|genom", editorial="editorial|commentary|opinion|perspective", diet="diet|nutrition|food consumption|meat|dairy|protein|milk", one_health="zoon|pathogen|antimicrobial|infection|disease|health|vector", environmental="soil|manure|grazing|pasture|carbon|climate|biodiversity|environment|water")
for(n in names(patterns))out[[n]]<-grepl(patterns[[n]],z$justification,ignore.case=TRUE,perl=TRUE)
s<-do.call(rbind,lapply(names(patterns),function(n)data.frame(indicator=n,fixed=sum(out[[n]]&out$sample=="fixed"),unseen=sum(out[[n]]&out$sample=="rotating_7"),total=sum(out[[n]]))))
write.csv(s,"diagnostics/v8_false_negative_indicators.csv",row.names=FALSE)
cat("Verified: 16 false negatives; 8 fixed and 8 unseen. No LLM calls. De-identified model-generated justifications saved as readable CSV.\n")
print(s)
print(out[,c("case","sample","model_exclusion_justification")],row.names=FALSE)
cat("Fixed false negatives previously excluded by V7:",sum(p$v7[match(z$record_id[z$set=="fixed"],p$record_id)]=="exclude",na.rm=TRUE),"\n")

cat("Paired fixed transitions (human, V7, V8):\n");print(with(p,table(human_decision,v7,v8,useNA="ifany")))
cat("Cost ledger:\n");print(fromJSON("archived/cost_ledger.json"))
cat("Protocol counts:\n");print(read.csv("archived/protocol_counts.csv"))
