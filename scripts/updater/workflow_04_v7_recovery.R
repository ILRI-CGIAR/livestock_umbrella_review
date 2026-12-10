library(jsonlite)
library(digest)
library(httr2)
stopifnot(!nzchar(Sys.getenv("OPENAI_API_KEY")))
dir.create("diagnostics",showWarnings=FALSE)
readj<-function(p)lapply(readLines(p,warn=FALSE,encoding="UTF-8"),fromJSON,simplifyVector=FALSE)
d<-read.csv("recovered/decisions.csv",stringsAsFactors=FALSE)
a<-readj("recovered/initial_votes_standard_responses.jsonl")
b<-readj("recovered/tie_break_votes_standard_responses.jsonl")
q<-readj("recovered/initial_votes_requests.jsonl")
tq<-readj("recovered/tie_break_votes_requests.jsonl")
id<-function(x)vapply(x,function(y)y$custom_id,character(1))
stopifnot(length(a)==2000L,length(b)==32L,!anyDuplicated(id(c(a,b))),setequal(id(a),id(q)),setequal(id(b),id(tq)),nrow(d)==1000L,!anyDuplicated(d$record_id),!anyNA(d$llm_decision),sum(d$set=="fixed")==500L,sum(d$set=="rotating_6")==500L)
prompt<-paste(readLines("recovered/prompt.txt",warn=FALSE,encoding="UTF-8"),collapse="\n")
stopifnot(identical(digest("recovered/prompt.txt",file=TRUE,algo="sha256"),digest("user_input/workflow04_screening_prompt_v7.txt",file=TRUE,algo="sha256")))
payload<-function(x)fromJSON(x$body$input[[2]]$content[[1]]$text,simplifyVector=FALSE)
allq<-c(q,tq)
stopifnot(all(vapply(allq,function(x)identical(names(payload(x)),c("title","abstract","keywords","journal"))&&identical(x$body$input[[1]]$content[[1]]$text,prompt)&&identical(x$body$model,"gpt-6-luna"),logical(1))))
meta<-lapply(q[grepl("_1$",id(q))],payload)
coverage<-data.frame(field=names(meta[[1]]),present=vapply(names(meta[[1]]),function(f)sum(vapply(meta,function(m)nzchar(m[[f]]),logical(1))),integer(1)))
coverage$missing<-1000L-coverage$present
print(coverage)
write.csv(coverage,"diagnostics/metadata_coverage.csv",row.names=FALSE)
`%||%`<-function(x,y)if(is.null(x))y else x
extract_output_text <- function(resp){
  for(it in resp$output %||% list()) if(is.list(it)&&identical(it$type,"message"))
    for(ct in it$content %||% list()) if(is.list(ct)&&identical(ct$type,"output_text")&&!is.null(ct$text)) return(as.character(ct$text))
  stop("No output_text returned by Responses API")
}

# Adapted from LivingEvidenceMap main workflow_04_luna_consensus.R:
# technical failures remain separate, any disagreement or technical failure
# enters pass 3, and only substantive votes count toward a majority.
parse_vote<-function(x){
 b<-x$response$body
 tryCatch({
  stopifnot(is.null(x$error),x$response$status_code==200L,identical(b$status,"completed"),startsWith(b$model,"gpt-6-luna"))
  p<-fromJSON(extract_output_text(b),simplifyVector=FALSE)
  stopifnot(length(p$decision)==1L,p$decision %in% c("include","exclude"),length(p$justification)==1L,nzchar(p$justification),is.logical(p$relevant_protocol),length(p$relevant_protocol)==1L,!is.na(p$relevant_protocol),!p$relevant_protocol||p$decision=="exclude")
  list(decision=p$decision,justification=p$justification,relevant_protocol=p$relevant_protocol,technical_failure=FALSE,error=NULL,usage=b$usage,model=b$model,response_id=b$id)
 },error=function(e)list(decision="uncertain",justification="Technical screening failure; retry required.",relevant_protocol=NA,technical_failure=TRUE,error=list(status=x$response$status_code,code=b$error$code %||% x$error$code,message=b$error$message %||% x$error$message %||% conditionMessage(e)),usage=b$usage,model=b$model,response_id=b$id))
}
needs_third<-function(a,b) isTRUE(a$technical_failure)||isTRUE(b$technical_failure)||a$decision!=b$decision||a$decision=="uncertain"||b$decision=="uncertain"
consensus<-function(a){
 votes<-vapply(a,function(x)x$decision,character(1))
 failures<-vapply(a,function(x)isTRUE(x$technical_failure),logical(1))
 substantive<-votes[!failures & votes %in% c("include","exclude")]
 nr<-sum(substantive=="include");ne<-sum(substantive=="exclude")
 if(nr>=2L)"include" else if(ne>=2L)"exclude" else "uncertain"
}

votes<-lapply(c(a,b),parse_vote);names(votes)<-id(c(a,b))
for(i in seq_len(nrow(d))){
 v<-votes[paste0(d$record_id[i],"_enriched_",1:3)]
 v<-Filter(Negate(is.null),v)
 stopifnot(length(v)>=2L,identical(consensus(v),d$llm_decision[i]))
 p<-vapply(v,function(x)if(isTRUE(x$technical_failure))NA else x$relevant_protocol,logical(1))
 flag<-if(any(p,na.rm=TRUE))TRUE else if(anyNA(p))NA else FALSE
 stopifnot(identical(flag,d$relevant_protocol[i]))
}
cat("PASS: all 1000 decisions and protocol flags independently reproduced from raw votes\n")
ledger<-fromJSON("original/cost_ledger.json")
stopifnot(ledger$requests==2032L,ledger$maximum_reserved_usd<=26,ledger$remaining_budget_usd>=0)
print(ledger)
file.copy("original/cost_ledger.json","diagnostics/cost_ledger.json",overwrite=TRUE)
metric<-function(z){
 ok<-!is.na(z$llm_decision);x<-z[ok,];tp<-sum(x$human_decision=="include"&x$llm_decision=="include");tn<-sum(x$human_decision=="exclude"&x$llm_decision=="exclude");fp<-sum(x$human_decision=="exclude"&x$llm_decision=="include");fn<-sum(x$human_decision=="include"&x$llm_decision=="exclude")
 n<-nrow(x);sens<-tp/(tp+fn);spec<-tn/(tn+fp);pr<-tp/(tp+fp);ag<-(tp+tn)/n;pe<-((tp+fn)*(tp+fp)+(tn+fp)*(tn+fn))/n^2
 data.frame(n=nrow(z),valid=n,TP=tp,TN=tn,FP=fp,FN=fn,sensitivity=sens,specificity=spec,balanced_accuracy=(sens+spec)/2,precision=pr,F1=2*tp/(2*tp+fp+fn),agreement=ag,kappa=(ag-pe)/(1-pe),human_inclusion_rate=(tp+fn)/n,llm_inclusion_rate=(tp+fp)/n)
}

old<-read.csv("prior/v6_combined_decisions.csv",stringsAsFactors=FALSE)
fixed<-d[d$set=="fixed",];old<-old[match(fixed$record_id,old$record_id),]
stopifnot(identical(old$record_id,fixed$record_id),identical(old$human_decision,fixed$human_decision))
perf<-rbind(cbind(set="V6 fixed",metric(old)),cbind(set="V7 fixed",metric(fixed)),cbind(set="V7 rotating",metric(d[d$set=="rotating_6",])),cbind(set="V7 combined",metric(d)))
print(perf);write.csv(perf,"diagnostics/performance.csv",row.names=FALSE)
trans<-as.data.frame(table(human=fixed$human_decision,v6=old$llm_decision,v7=fixed$llm_decision,useNA="ifany"))
print(trans);write.csv(trans,"diagnostics/paired_transitions.csv",row.names=FALSE)
flags<-read.csv("recovered/relevant_protocols.csv",stringsAsFactors=FALSE)
stopifnot(setequal(flags$record_id,d$record_id[which(d$relevant_protocol)]))
print(data.frame(protocols=nrow(flags),flagged_included=sum(flags$llm_decision=="include",na.rm=TRUE),unresolved=sum(is.na(d$relevant_protocol))))
file.copy("original/protocol_counts.csv","diagnostics/protocol_counts.csv",overwrite=TRUE)
# Inspect source RIS tag frequencies without exposing records.
for(p in list.files("inputs",pattern="\\.ris$",full.names=TRUE)){
 lines<-readLines(p,warn=FALSE,encoding="UTF-8")
 tags<-sub("  -.*$","",grep("^[A-Z0-9]{2}  -",lines,value=TRUE))
 counts<-as.data.frame(table(tags));counts$file<-basename(p)
 write.table(counts,"diagnostics/source_ris_tags.csv",sep=",",row.names=FALSE,col.names=!file.exists("diagnostics/source_ris_tags.csv"),append=file.exists("diagnostics/source_ris_tags.csv"))
 cat(basename(p),"keyword KW tags:",sum(tags=="KW"),"\n")
}
# Reconcile the existing restricted Zenodo draft with the complete encrypted archive.
token<-Sys.getenv("ZENODO_ACCESS_TOKEN");stopifnot(nzchar(token))
draft<-trimws(readLines("original/zenodo_draft_id.txt",warn=FALSE)[1])
stopifnot(grepl("^[0-9]+$",draft))
z<-function(url) {stopifnot(grepl("^https://zenodo\\.org/api/",url));request(url)|>req_auth_bearer_token(token)|>req_timeout(300)}
dep<-req_perform(z(paste0("https://zenodo.org/api/deposit/depositions/",draft)))|>resp_body_json(simplifyVector=FALSE)
stopifnot(identical(dep$metadata$access_right,"restricted"),!isTRUE(dep$submitted))
files<-c("original/screening-data.tar.gz.enc","original/SHA256SUMS",list.files("diagnostics",full.names=TRUE))
for(p in files){
 response<-req_perform(z(paste0(dep$links$bucket,"/",basename(p)))|>req_method("PUT")|>req_body_file(p))
 stopifnot(resp_status(response) %in% 200:299)
}
cat("PASS: complete encrypted archive and aggregate diagnostics reconciled to restricted Zenodo draft",draft,"\n")
