library(jsonlite)
dir.create("diagnostics",showWarnings=FALSE)
x<-read.csv("recovered/decisions.csv",stringsAsFactors=FALSE)
v2<-read.csv("previous/decisions.csv",stringsAsFactors=FALSE)
p<-read.csv("recovered/paired_fixed_comparison.csv",stringsAsFactors=FALSE)
stopifnot(nrow(x)==1000L,!anyDuplicated(x$record_id),!anyNA(x$llm_decision),sum(x$set=="fixed")==500L,sum(x$set=="rotating_2")==500L,nrow(p)==500L,!anyDuplicated(p$record_id),nrow(v2)==1000L,!anyDuplicated(v2$record_id))
stopifnot(setequal(p$record_id,x$record_id[x$set=="fixed"]),all(p$v3==x$llm_decision[match(p$record_id,x$record_id)]),all(p$v2==v2$llm_decision[match(p$record_id,v2$record_id)]))
x$previous<-p$v2[match(x$record_id,p$record_id)]
x$previous_justification<-v2$justification[match(x$record_id,v2$record_id)]
x$disagreement_type<-ifelse(x$set=="rotating_2",ifelse(x$human_decision!=x$llm_decision,"unseen_disagreement","unseen_agreement"),ifelse(x$previous!=x$llm_decision,ifelse(x$human_decision==x$llm_decision,"resolved","introduced"),ifelse(x$human_decision!=x$llm_decision,"persistent","stable_agreement")))
z<-x[x$disagreement_type %in% c("resolved","introduced","persistent","unseen_disagreement"),]
# Derive expected group counts independently from the archived paired decisions.
expected<-c(resolved=sum(p$v2!=p$human_decision & p$v3==p$human_decision),introduced=sum(p$v2==p$human_decision & p$v3!=p$human_decision),persistent=sum(p$v2!=p$human_decision & p$v3!=p$human_decision),unseen_disagreement=sum(x$set=="rotating_2" & x$human_decision!=x$llm_decision))
observed<-table(factor(z$disagreement_type,levels=names(expected)))
cat("Expected diagnostic group counts:",paste(names(expected),expected,collapse="; "),"\n")
stopifnot(identical(as.integer(observed),as.integer(expected)),nrow(z)==sum(expected),sum(expected[c("persistent","introduced")])==sum(p$v3!=p$human_decision),sum(expected[c("persistent","resolved")])==sum(p$v2!=p$human_decision))
rows<-lapply(readLines("recovered/screening_results.jsonl",warn=FALSE,encoding="UTF-8"),fromJSON,simplifyVector=FALSE)
ids<-vapply(rows,function(q)q$record_id,character(1))
stopifnot(!anyDuplicated(ids),setequal(ids,x$record_id))
# Reuse exact metadata sent to model, never print restricted data.
reqs<-lapply(readLines("recovered/initial_votes_requests.jsonl",warn=FALSE,encoding="UTF-8"),fromJSON,simplifyVector=FALSE)
rid<-vapply(reqs,function(q)sub("_enriched_[12]$","",q$custom_id),character(1))
stopifnot(length(reqs)==2000L,all(table(rid)==2L),setequal(rid,x$record_id))
for(n in c("title","abstract","year","language","publication_type","keywords"))z[[n]]<-""
for(i in seq_len(nrow(z))){
 q<-reqs[[match(z$record_id[i],rid)]]
 d<-fromJSON(q$body$input[[2]]$content[[1]]$text)
 for(n in names(d))z[[n]][i]<-d[[n]]
}
patterns<-c(
 methods="systematic (search|method|evidence|review|synthesis)|narrative|review methods|meta.analysis|study design|searching|evidence.gathering|secondary research|primary (research|study|data|experiment)|synthesis design",
 livestock="livestock (connection|component|system|specific|related)|terrestrial livestock|animal.source|livestock evidence|livestock products|livestock relevance|animal population|livestock commodity",
 outcomes="outcome domain|eligible outcome|nutrition|food security|livelihood|productivity|production performance|soil|biodiversity|environmental|one health|disease|health",
 geography="geograph|eligible countr|lmic|high.income|country|countries|region",
 primary="primary (research|study|data|experiment|empirical)|genomic validation|individual (study|experiment)|original data",
 equine="equin|horse|donkey|mule",
 laboratory="in vitro|laboratory|embryo|cell culture",
 editorial="editorial|commentary|opinion|perspective|protocol without",
 diet="diet|nutrition|food consumption|meat|dairy|protein|milk",
 one_health="zoon|pathogen|antimicrobial|infection|disease|health|vector",
 environmental="soil|manure|grazing|pasture|carbon|climate|biodiversity|environment|water",
 mixed_scope="broader|multiple|distinguish|separat|incidental|not specific|not explicit|unspecified|not reported|not indicate|does not establish")

for(n in names(patterns))z[[n]]<-grepl(patterns[[n]],z$justification,ignore.case=TRUE,perl=TRUE)
# Lexical indicators are not substantive case adjudication.
write.csv(z,"diagnostics_private.csv",row.names=FALSE)
cat("VERIFIED groups\n");print(with(z,table(disagreement_type,human_decision,llm_decision)))
for(s in unique(z$disagreement_type))for(d in c("include","exclude")){
 a<-z[z$disagreement_type==s&z$llm_decision==d,]
 cat("GROUP",s,"V3",d,"n",nrow(a),"\n")
 for(n in names(patterns))cat("INDICATOR",n,sum(a[[n]]),"\n")
}
ledger<-fromJSON("archived/cost_ledger.json")
stopifnot(ledger$requests==2024L,is.finite(ledger$estimated_cost_upper_usd),is.finite(ledger$cached_fraction_all_input))
cat("LEDGER\n");print(ledger)
for(f in c("performance_ci.csv","paired_delta_ci.csv")){cat("REPORT",f,"\n");print(read.csv(file.path("archived",f)))}
cat("PROVIDER BATCH STATUS AND COUNTS (no new requests)\n")
b<-fromJSON("recovered/prior_project_batches.json",simplifyVector=FALSE)
for(q in b)cat(q$id,q$status,toJSON(q$request_counts,auto_unbox=TRUE),"\n")
