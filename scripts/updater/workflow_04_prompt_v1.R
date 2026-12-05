library(httr2)
library(jsonlite)
library(digest)
dir.create("outputs",showWarnings=FALSE);dir.create("diagnostics",showWarnings=FALSE);dir.create("inputs",showWarnings=FALSE)
cfg<-fromJSON("user_input/workflow04_screening_config.json")
prompt<-paste(readLines(cfg$prompt_path,warn=FALSE,encoding="UTF-8"),collapse="\n")
sha<-function(p)digest(p,algo="sha256",file=TRUE,serialize=FALSE)
key<-Sys.getenv("OPENAI_API_KEY");token<-Sys.getenv("ZENODO_ACCESS_TOKEN")
stopifnot(nzchar(key),nzchar(token),identical(cfg$model,"gpt-6-luna"),identical(cfg$api,"batch"),cfg$budget_usd==26,identical(cfg$votes,"two_independent_then_third_only_if_disagree"))
zreq<-function(url){stopifnot(length(url)==1L,grepl("^https://zenodo\\.org/api/",url));request(url)|>req_auth_bearer_token(token)|>req_retry(max_tries=3)|>req_timeout(180)}
base<-paste0("https://zenodo.org/api/deposit/depositions/",cfg$source_deposit)
d<-req_perform(zreq(base))|>resp_body_json(simplifyVector=FALSE)
fs<-d$files
if(!length(fs))fs<-req_perform(zreq(paste0(base,"/files")))|>resp_body_json(simplifyVector=FALSE)
nm<-vapply(fs,function(x)if(is.null(x$filename))x$key else x$filename,character(1))
download<-function(n){
 f<-fs[[match(n,nm)]];url<-f$links$download;if(is.null(url))url<-f$links$content
 req_perform(zreq(url),path=file.path("inputs",n))
}
for(n in c("record_index_enriched.csv","include_original.ris","exclude_original.ris","include_enriched.ris","exclude_enriched.ris","output_manifest.csv"))download(n)
man<-read.csv("inputs/output_manifest.csv",stringsAsFactors=FALSE)
for(n in setdiff(list.files("inputs"),"output_manifest.csv"))stopifnot(identical(sha(file.path("inputs",n)),man$sha256[match(n,man$file)]))
idx<-read.csv("inputs/record_index_enriched.csv",stringsAsFactors=FALSE)
stopifnot(nrow(idx)==41641,!anyDuplicated(idx$record_id),sum(idx$block=="human_1")==4163,sum(idx$block=="human_2")==4177)
# Allocate reproducibly, using stratified samples and never revealing human labels to the model.
set.seed(cfg$seed)
sample_strat<-function(pool,n){
 pos<-pool[idx$decision[pool]=="include"];neg<-setdiff(pool,pos)
 k<-round(n*length(pos)/length(pool))
 sample(c(sample(pos,k),sample(neg,n-k)))
}
alloc<-rep("unscreened",nrow(idx))
p1<-which(idx$block=="human_1");p2<-which(idx$block=="human_2")
for(s in c("fixed",paste0("rotating_",1:4))){
 z<-sample_strat(p1,500);alloc[z]<-s;p1<-setdiff(p1,z)
}
alloc[p1]<-"development_reserve"
z<-sample_strat(p2,1177);alloc[z]<-"intermediate";alloc[setdiff(p2,z)]<-"final_holdout"
stopifnot(sum(alloc=="fixed")==500,sum(alloc=="rotating_1")==500,sum(alloc=="final_holdout")==3000,sum(alloc=="development_reserve")==1663)
allocation<-data.frame(record_id=idx$record_id,block=idx$block,set=alloc)
write.csv(allocation,"outputs/allocation.csv",row.names=FALSE)
write.csv(as.data.frame(table(alloc,idx$decision)),"diagnostics/allocation_counts.csv",row.names=FALSE)
read_ris<-function(p){
 x<-readLines(p,warn=FALSE,encoding="UTF-8");s<-grep("^TY  -",x);e<-grep("^ER  -",x)
 stopifnot(length(s)==length(e),all(s<e),all(e[-length(e)]<s[-1]))
 lapply(seq_along(s),function(i)x[s[i]:e[i]])
}
extract_fields<-function(z){
 g<-cumsum(grepl("^[A-Z0-9]{2}  -",z))
 field<-function(tags){
  ix<-which(grepl(paste0("^(",paste(tags,collapse="|"),")  -"),z))
  v<-vapply(ix,function(j){a<-z[g==g[j]];a[1]<-sub("^[A-Z0-9]{2}  - *","",a[1]);trimws(paste(a,collapse=" "))},character(1))
  v[nzchar(v)]
 }
 list(title=paste(field(c("TI","T1","CT")),collapse=" | "),abstract=paste(field(c("AB","N2")),collapse="\n"),year=paste(field(c("PY","Y1","DA")),collapse=" | "),language=paste(field("LA"),collapse=" | "),publication_type=paste(field("TY"),collapse=" | "),keywords=paste(field("KW"),collapse=" | "))
}
stopifnot(identical(cfg$v1_test_set,"fixed"),cfg$v1_test_n==500L,identical(cfg$paired_abstract_comparison,FALSE))
target<-which(alloc=="fixed")
stopifnot(length(target)==500L,all(idx$block[target]=="human_1"))
target_enriched<-target
records<-list()
for(dec in c("include","exclude")){
 ix<-which(idx$decision==dec)
 orig<-read_ris(file.path("inputs",paste0(dec,"_original.ris")))
 enr<-read_ris(file.path("inputs",paste0(dec,"_enriched.ris")))
 stopifnot(length(ix)==length(orig),length(ix)==length(enr),all(vapply(orig,function(z)digest(z,algo="sha256"),character(1))==idx$raw_sha256[ix]))
 for(k in which(ix %in% target_enriched)){
  i<-ix[k];records[[length(records)+1L]]<-list(id=idx$record_id[i],view="enriched",data=extract_fields(enr[[k]]))
 }

}
stopifnot(length(records)==500L,!anyDuplicated(vapply(records,function(x)x$id,character(1))),setequal(vapply(records,function(x)x$id,character(1)),idx$record_id[target]),all(vapply(records,function(x)x$view=="enriched",logical(1))))
set.seed(cfg$seed+1L);records<-records[sample.int(length(records))]
schema<-list(type="object",properties=list(decision=list(type="string",enum=c("include","exclude")),justification=list(type="string")),required=c("decision","justification"),additionalProperties=FALSE)
make_body<-function(rec)list(model=cfg$model,store=FALSE,reasoning=list(effort=cfg$reasoning_effort),input=list(list(role="system",content=list(list(type="input_text",text=prompt))),list(role="user",content=list(list(type="input_text",text=toJSON(rec$data,auto_unbox=TRUE))))),text=list(verbosity="low",format=list(type="json_schema",name="livestock_screening",strict=TRUE,schema=schema)),max_output_tokens=cfg$max_output_tokens)
# Test payload locally before the first paid request.
b<-make_body(records[[1]]);stopifnot(identical(b$input[[1]]$content[[1]]$text,prompt),!any(c("decision","record_id","block","set") %in% names(records[[1]]$data)))
writeLines(toJSON(list(prompt_version=cfg$prompt_version,prompt_sha256=sha(cfg$prompt_path),model=cfg$model,reasoning_effort=cfg$reasoning_effort,initial_requests=2L*length(records),maximum_requests=3L*length(records),main_test_records=length(target),paired_abstract_records=0L),auto_unbox=TRUE,pretty=TRUE),"diagnostics/run_config.json")
file.copy(cfg$prompt_path,"outputs/prompt.txt")
file.copy("user_input/workflow04_screening_config.json","outputs/config.json")
# Batch API only. Every independent vote is its own request; never send earlier votes.
# Conservative upper bound: UTF-8 bytes of full JSON body plus 1024 input tokens,
# charged at the more expensive cache-write rate, and maximum output tokens.
# No assumed cache savings when authorising spend.
request_bound<-function(rec){
 body<-toJSON(make_body(rec),auto_unbox=TRUE)
 (nchar(body,type="bytes")+1024)*cfg$pricing$cache_write_per_million/1e6+
 cfg$max_output_tokens*cfg$pricing$output_per_million/1e6
}
bounds<-vapply(records,request_bound,numeric(1))
reserved<-cfg$prior_screening_spend_usd+3*sum(bounds)
stopifnot(is.finite(reserved),reserved<=cfg$budget_usd)
writeLines(toJSON(list(ceiling_usd=cfg$budget_usd,prior_spend_usd=cfg$prior_screening_spend_usd,maximum_reserved_usd=reserved,cache_assumed_for_authorisation=FALSE,method="Conservative input byte bound plus output cap, up to three votes per record"),auto_unbox=TRUE,pretty=TRUE),"diagnostics/budget_preflight.json")
cat("Maximum reserved screening expenditure USD:",reserved,"\n")
new<-req_perform(zreq("https://zenodo.org/api/deposit/depositions")|>req_method("POST")|>req_body_json(list(metadata=list(title=paste("Livestock W04 V1 Luna batch screening",Sys.getenv("GITHUB_RUN_ID")),upload_type="dataset",description="Restricted V1 screening decisions, allocation, batch IDs and cost ledger.",access_right="restricted",creators=list(list(name="ILRI Livestock Umbrella Review"))))))|>resp_body_json(simplifyVector=FALSE)
writeLines(as.character(new$id),"diagnostics/zenodo_draft_id.txt")
upload<-function(p)req_perform(zreq(paste0(new$links$bucket,"/",basename(p)))|>req_method("PUT")|>req_body_file(p))
for(p in c(list.files("outputs",full.names=TRUE),"diagnostics/budget_preflight.json","diagnostics/run_config.json"))upload(p)
api<-function(path)request(paste0("https://api.openai.com",path))|>req_auth_bearer_token(key)|>req_timeout(180)

# A cancelled Actions runner may leave an OpenAI batch alive. Check the provider,
# rather than assuming cancellation prevented submission. Never duplicate a prior batch.
seen<-list();after<-NULL
repeat{
 q<-api("/v1/batches")|>req_url_query(limit=100)
 if(!is.null(after))q<-q|>req_url_query(after=after)
 page<-req_perform(q|>req_retry(max_tries=3))|>resp_body_json(simplifyVector=FALSE)
 stopifnot(!is.null(page$data),!is.null(page$has_more))
 seen<-c(seen,Filter(function(b){
  m<-b$metadata
  !is.null(m)&&identical(m$project,"livestock_umbrella_review")
 },page$data))
 if(!isTRUE(page$has_more))break
 next_after<-page$last_id;stopifnot(length(next_after)==1L,nzchar(next_after),!identical(next_after,after))
 after<-next_after
}
writeLines(toJSON(seen,auto_unbox=TRUE,pretty=TRUE),"outputs/prior_project_batches.json");upload("outputs/prior_project_batches.json")
resume_id<-"batch_6b13d887a47c8190aa1510fd40a8a696"
stopifnot(length(seen)==1L,identical(seen[[1]]$id,resume_id))
cat("Resuming existing initial batch; no repeat of successful requests.\n")

# Do not retry submission POSTs automatically: duplicate batches could incur cost.
id_of<-function(rec,v)paste(rec$id,rec$view,v,sep="_")
batch_round<-function(indices,votes,label){
 reqs<-list()
 for(v in votes)for(i in indices)reqs[[length(reqs)+1L]]<-list(custom_id=id_of(records[[i]],v),method="POST",url="/v1/responses",body=make_body(records[[i]]))
 ids<-vapply(reqs,function(x)x$custom_id,character(1));stopifnot(!anyDuplicated(ids),length(ids)>0,all(indices %in% seq_len(500L)),!anyDuplicated(indices),if(label=="initial_votes") identical(votes,1:2)&&length(ids)==1000L else length(votes)==1L&&votes %in% 1:3&&length(ids)<=500L)
 p<-file.path("outputs",paste0(label,"_requests.jsonl"))
 writeLines(vapply(reqs,function(x)as.character(toJSON(x,auto_unbox=TRUE)),character(1)),p,useBytes=TRUE)
 upload(p)
 state<-file.path("outputs",paste0(label,"_batch_state.json"))
 persist<-function(x){writeLines(toJSON(x,auto_unbox=TRUE,pretty=TRUE),state);upload(state)}
 if(label=="initial_votes"){
  b<-req_perform(api(paste0("/v1/batches/",resume_id))|>req_retry(max_tries=3))|>resp_body_json(simplifyVector=FALSE)
  stopifnot(identical(b$id,resume_id),identical(b$status,"completed"))
  # Verify the original submitted request IDs and full bodies before reusing votes.
  oldfile<-file.path("outputs","original_submitted_requests.jsonl")
  req_perform(api(paste0("/v1/files/",b$input_file_id,"/content"))|>req_retry(max_tries=3),path=oldfile)
  original<-lapply(readLines(oldfile,warn=FALSE,encoding="UTF-8"),fromJSON,simplifyVector=FALSE)
  expected<-setNames(reqs,ids)
  stopifnot(length(original)==length(ids),setequal(vapply(original,function(x)x$custom_id,character(1)),ids))
  for(q in original)stopifnot(identical(toJSON(q$body,auto_unbox=TRUE),toJSON(fromJSON(toJSON(expected[[q$custom_id]]$body,auto_unbox=TRUE),simplifyVector=FALSE),auto_unbox=TRUE)))
  cat("PASS: existing batch request bodies verified\n")
 }else{
  f<-req_perform(api("/v1/files")|>req_body_multipart(purpose="batch",file=curl::form_file(p)))|>resp_body_json(simplifyVector=FALSE)
  stopifnot(nzchar(f$id))
  persist(list(input_file_id=f$id,stage="file_uploaded",count=length(ids)))
  b<-req_perform(api("/v1/batches")|>req_body_json(list(input_file_id=f$id,endpoint="/v1/responses",completion_window="24h",metadata=list(project="livestock_umbrella_review",run=Sys.getenv("GITHUB_RUN_ID"),round=label)),auto_unbox=TRUE))|>resp_body_json(simplifyVector=FALSE)
 }
 stopifnot(nzchar(b$id));bid<-b$id
 persist(b);cat("Batch",label,bid,"requests",length(ids),"\n")
 started<-Sys.time()
 repeat{
  if(b$status %in% c("completed","failed","expired","cancelled"))break
  Sys.sleep(60)
  b<-req_perform(api(paste0("/v1/batches/",bid))|>req_retry(max_tries=3))|>resp_body_json(simplifyVector=FALSE)
  ct<-b$request_counts
  cat(format(Sys.time(),"%H:%M:%S"),label,b$status,"completed",ct$completed,"failed",ct$failed,"total",ct$total,"elapsed min",round(as.numeric(difftime(Sys.time(),started,units="mins")),1),"\n");flush.console()
  persist(b)
 }
 out<-list()
 for(kind in c("output","error")){
  fid<-b[[paste0(kind,"_file_id")]]
  if(!is.null(fid)&&nzchar(fid)){
   dst<-file.path("outputs",paste0(label,"_",kind,".jsonl"))
   req_perform(api(paste0("/v1/files/",fid,"/content"))|>req_retry(max_tries=3),path=dst)
   upload(dst)
   out<-c(out,lapply(readLines(dst,warn=FALSE,encoding="UTF-8"),fromJSON,simplifyVector=FALSE))
  }
 }
 got<-vapply(out,function(x)x$custom_id,character(1))
 stopifnot(!anyDuplicated(got),all(got %in% ids))
 # Preserve all output and errors even if a batch is incomplete.
 stopifnot(identical(b$status,"completed"),setequal(got,ids))
 setNames(out,got)
}
parse_vote<-function(x){
 stopifnot(is.null(x$error),x$response$status_code==200L)
 b<-x$response$body
 stopifnot(identical(b$status,"completed"),startsWith(b$model,"gpt-6-luna"))
 a<-unlist(lapply(Filter(function(q)identical(q$type,"message"),b$output),function(q)q$content),recursive=FALSE)
 z<-Filter(function(q)identical(q$type,"output_text"),a);stopifnot(length(z)==1L)
 p<-fromJSON(z[[1]]$text)
 stopifnot(length(p$decision)==1L,p$decision %in% c("include","exclude"),length(p$justification)==1L,nzchar(p$justification))
 list(decision=p$decision,justification=p$justification,usage=b$usage,model=b$model,response_id=b$id)
}
safe_vote<-function(x){
 tryCatch(parse_vote(x),error=function(e)NULL)
}
# Parser tests: a failed response must never terminate the entire batch.
stopifnot(is.null(safe_vote(list(response=list(status_code=500L),error=NULL))))
first<-batch_round(seq_along(records),1:2,"initial_votes")
classify<-function(x){
 if(!is.null(safe_vote(x)))return("valid")
 status<-x$response$status_code
 code<-x$response$body$error$code
 if(is.null(code))code<-x$error$code
 if(is.null(code))code<-"unknown"
 paste0(if(is.null(status))"no_http" else status,":",code)
}
classes<-vapply(first,classify,character(1))
print(table(classes))
write.csv(as.data.frame(table(classes)),"diagnostics/initial_response_status.csv",row.names=FALSE)
upload("diagnostics/initial_response_status.csv")
# Preserve successful responses and usage before any retry. Never classify errors as exclusions.
good<-Filter(Negate(is.null),lapply(first,safe_vote))
writeLines(vapply(good,function(v)as.character(toJSON(v,auto_unbox=TRUE)),character(1)),"outputs/valid_initial_votes.jsonl")
upload("outputs/valid_initial_votes.jsonl")
# Budget reserve includes the original 1000 requests, one retry of missing votes,
# and potential third votes. No cache savings assumed.
bad<-names(classes)[classes!="valid"]
retryable<-function(x){
 s<-x$response$status_code
 code<-x$response$body$error$code
 if(is.null(code))code<-x$error$code
 (!is.null(s)&&s %in% c(408,429,500,502,503,504)&&!identical(code,"insufficient_quota"))||
 (!is.null(code)&&code %in% c("batch_expired","request_timeout","server_error","internal_server_error"))
}
if(length(bad)){
 retry_ok<-vapply(first[bad],retryable,logical(1))
 # Provider parameter errors are not transient and must be diagnosed, not blindly resubmitted.
 if(!all(retry_ok)){
  cat("Non-transient response errors:",sum(!retry_ok),"; successful votes preserved:",length(good),"\n")
  stop("Non-transient provider errors require correction; no repeat requests submitted")
 }
 retry_reserve<-sum(vapply(bad,function(id){i<-match(sub("_[123]$","",id),vapply(records,function(x)paste(x$id,x$view,sep="_"),character(1)));bounds[i]},numeric(1)))
 stopifnot(is.finite(retry_reserve),reserved+retry_reserve<=cfg$budget_usd)
 reserved<-reserved+retry_reserve
 cat("Retrying only",length(bad),"transient failed votes; cumulative maximum reserve USD",reserved,"\n")
 for(v in 1:2){
  ix<-which(vapply(records,function(q)id_of(q,v)%in%bad,logical(1)))
  if(length(ix)){
   recovered<-batch_round(ix,v,paste0("retry_vote_",v))
   first[names(recovered)]<-recovered
  }
 }
}
v1<-lapply(records,function(x)safe_vote(first[[id_of(x,1)]]))
v2<-lapply(records,function(x)safe_vote(first[[id_of(x,2)]]))
stopifnot(all(!vapply(v1,is.null,logical(1))),all(!vapply(v2,is.null,logical(1))))
disagree<-which(vapply(v1,function(x)x$decision,character(1))!=vapply(v2,function(x)x$decision,character(1)))
cat("Initial votes agree:",500-length(disagree),"/500; third votes:",length(disagree),"\n");flush.console()
v3<-vector("list",length(records))
if(length(disagree)){
 third<-batch_round(disagree,3L,"tie_break_votes")
 for(i in disagree)v3[[i]]<-safe_vote(third[[id_of(records[[i]],3)]])
 stopifnot(all(!vapply(v3[disagree],is.null,logical(1))))
}
rows<-lapply(seq_along(records),function(i){
 a<-Filter(Negate(is.null),list(v1[[i]],v2[[i]],v3[[i]]))
 ds<-vapply(a,function(x)x$decision,character(1))
 decision<-names(which.max(table(ds)))
 stopifnot(sum(ds==decision)>=2L)
 list(record_id=records[[i]]$id,view=records[[i]]$view,decision=decision,justification=paste(vapply(a[ds==decision],function(x)x$justification,character(1)),collapse=" | "),votes=a)
})
path<-"outputs/screening_results.jsonl"
writeLines(vapply(rows,function(x)as.character(toJSON(x,auto_unbox=TRUE,null="null")),character(1)),path,useBytes=TRUE)
upload(path)
allvotes<-unlist(lapply(rows,function(x)x$votes),recursive=FALSE)
num<-function(x){if(is.null(x))0 else as.numeric(x)}
usage<-do.call(rbind,lapply(allvotes,function(x){
 u<-x$usage;stopifnot(!is.null(u$input_tokens),!is.null(u$output_tokens))
 data.frame(input=num(u$input_tokens),cached=num(u$input_tokens_details$cached_tokens),output=num(u$output_tokens))
}))
# Conservative billed upper estimate: all non-cached tokens charged at cache-write rate.
cost<-sum((usage$input-usage$cached)*cfg$pricing$cache_write_per_million+usage$cached*cfg$pricing$cached_input_per_million+usage$output*cfg$pricing$output_per_million)/1e6
ledger<-list(requests=nrow(usage),input_tokens=sum(usage$input),cached_tokens=sum(usage$cached),output_tokens=sum(usage$output),cached_fraction_all_input=sum(usage$cached)/sum(usage$input),estimated_cost_upper_usd=cost,prior_spend_usd=cfg$prior_screening_spend_usd,remaining_budget_usd=cfg$budget_usd-cfg$prior_screening_spend_usd-cost,third_votes=length(disagree),maximum_reserved_usd=reserved)
writeLines(toJSON(ledger,auto_unbox=TRUE,pretty=TRUE),"diagnostics/cost_ledger.json");upload("diagnostics/cost_ledger.json")
stopifnot(cost<=reserved,cost+cfg$prior_screening_spend_usd<=cfg$budget_usd)
results<-rows
df<-do.call(rbind,lapply(results,function(v)data.frame(record_id=v$record_id,view=v$view,llm_decision=if(is.null(v$decision))NA_character_ else v$decision,justification=if(is.null(v$justification))NA_character_ else v$justification)))
j<-match(df$record_id,idx$record_id)
df$human_decision<-idx$decision[j];df$set<-alloc[j];df$abstract_recovered<-idx$abstract_recovered[j]
write.csv(df,"outputs/decisions.csv",row.names=FALSE)
metric<-function(z){
 ok<-!is.na(z$llm_decision);x<-z[ok,];tp<-sum(x$human_decision=="include"&x$llm_decision=="include");tn<-sum(x$human_decision=="exclude"&x$llm_decision=="exclude");fp<-sum(x$human_decision=="exclude"&x$llm_decision=="include");fn<-sum(x$human_decision=="include"&x$llm_decision=="exclude")
 n<-nrow(x);sens<-tp/(tp+fn);spec<-tn/(tn+fp);pr<-tp/(tp+fp);ag<-(tp+tn)/n;pe<-((tp+fn)*(tp+fp)+(tn+fp)*(tn+fn))/n^2
 data.frame(n=nrow(z),valid=n,TP=tp,TN=tn,FP=fp,FN=fn,sensitivity=sens,specificity=spec,balanced_accuracy=(sens+spec)/2,precision=pr,F1=2*tp/(2*tp+fp+fn),agreement=ag,kappa=(ag-pe)/(1-pe),human_inclusion_rate=(tp+fn)/n,llm_inclusion_rate=(tp+fp)/n)
}
stopifnot(nrow(df)==500L,all(df$set=="fixed"),all(df$view=="enriched"))
m<-cbind(set="fixed",metric(df))
write.csv(m,"diagnostics/performance.csv",row.names=FALSE);print(m)
for(p in c(list.files("outputs",full.names=TRUE),list.files("diagnostics",full.names=TRUE)))if(basename(p)!="run.log")upload(p)
stopifnot(all(!is.na(df$llm_decision)))
cat("PASS: V1 development screening completed; validation and holdout untouched\n")
