library(httr2)
library(jsonlite)
library(digest)
dir.create("outputs",showWarnings=FALSE);dir.create("diagnostics",showWarnings=FALSE);dir.create("inputs",showWarnings=FALSE)
cfg<-fromJSON("user_input/workflow04_screening_config_v7_standard.json")
prompt<-paste(readLines(cfg$prompt_path,warn=FALSE,encoding="UTF-8"),collapse="\n")
stopifnot(identical(cfg$prompt_version,"v7"),nchar(prompt)>30000L)
sha<-function(p)digest(p,algo="sha256",file=TRUE,serialize=FALSE)
key<-Sys.getenv("OPENAI_API_KEY");token<-Sys.getenv("ZENODO_ACCESS_TOKEN")
stopifnot(nzchar(key),nzchar(token),identical(cfg$model,"gpt-6-luna"),identical(cfg$api,"standard"),cfg$budget_usd==26,identical(cfg$votes,"two_independent_then_third_only_if_disagree"))
zreq<-function(url){stopifnot(length(url)==1L,grepl("^https://zenodo\\.org/api/",url));request(url)|>req_auth_bearer_token(token)|>req_retry(max_tries=3)|>req_timeout(180)}
# Source files are restored from the checksum-verified W02 enrichment archive.
required<-c("record_index_enriched.csv","include_original.ris","exclude_original.ris","include_enriched.ris","exclude_enriched.ris","output_manifest.csv")
stopifnot(all(file.exists(file.path("inputs",required))))
man<-read.csv("inputs/output_manifest.csv",stringsAsFactors=FALSE)
for(n in setdiff(required,"output_manifest.csv"))stopifnot(identical(sha(file.path("inputs",n)),man$sha256[match(n,man$file)]))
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
prior_allocation<-read.csv("prior_v1/allocation.csv",stringsAsFactors=FALSE)
stopifnot(identical(allocation,prior_allocation))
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
 list(title=paste(field(c("TI","T1","CT")),collapse=" | "),abstract=paste(field(c("AB","N2")),collapse="\n"),keywords=paste(unique(field("KW")),collapse=" | "),journal=paste(unique(field(c("JO","JF","JA","J2","T2","BT"))),collapse=" | "))
}
stopifnot(identical(cfg$v7_test_sets,c("fixed","rotating_6")),cfg$v7_test_n==1000L,identical(cfg$paired_abstract_comparison,FALSE))

prior_decisions<-read.csv("prior_v1/decisions.csv",stringsAsFactors=FALSE)
stopifnot(nrow(prior_decisions)==500L,!anyDuplicated(prior_decisions$record_id),setequal(prior_decisions$record_id,idx$record_id[alloc=="fixed"]),all(prior_decisions$human_decision==idx$decision[match(prior_decisions$record_id,idx$record_id)]))
prior_v2_decisions<-read.csv("prior_v2/decisions.csv",stringsAsFactors=FALSE)
stopifnot(nrow(prior_v2_decisions)==1000L,!anyDuplicated(prior_v2_decisions$record_id),!anyNA(prior_v2_decisions$llm_decision),setequal(prior_v2_decisions$record_id,idx$record_id[alloc %in% c("fixed","rotating_1")]),all(prior_v2_decisions$human_decision==idx$decision[match(prior_v2_decisions$record_id,idx$record_id)]),length(intersect(prior_v2_decisions$record_id,idx$record_id[alloc=="rotating_2"]))==0L,identical(allocation,read.csv("prior_v2/allocation.csv",stringsAsFactors=FALSE)))
prior_v3_decisions<-read.csv("prior_v3/decisions.csv",stringsAsFactors=FALSE)
stopifnot(nrow(prior_v3_decisions)==1000L,!anyDuplicated(prior_v3_decisions$record_id),!anyNA(prior_v3_decisions$llm_decision),setequal(prior_v3_decisions$record_id,idx$record_id[alloc %in% c("fixed","rotating_2")]),all(prior_v3_decisions$human_decision==idx$decision[match(prior_v3_decisions$record_id,idx$record_id)]),identical(allocation,read.csv("prior_v3/allocation.csv",stringsAsFactors=FALSE)))
stopifnot(length(intersect(c(prior_decisions$record_id,prior_v2_decisions$record_id,prior_v3_decisions$record_id),idx$record_id[alloc=="rotating_3"]))==0L)
prior_v4_decisions<-read.csv("prior_v4/decisions.csv",stringsAsFactors=FALSE)
stopifnot(nrow(prior_v4_decisions)==1000L,!anyDuplicated(prior_v4_decisions$record_id),sum(is.na(prior_v4_decisions$llm_decision))==1L,!anyNA(prior_v4_decisions$llm_decision[prior_v4_decisions$set=="fixed"]),setequal(prior_v4_decisions$record_id,idx$record_id[alloc %in% c("fixed","rotating_3")]),all(prior_v4_decisions$human_decision==idx$decision[match(prior_v4_decisions$record_id,idx$record_id)]),identical(allocation,read.csv("prior_v4/allocation.csv",stringsAsFactors=FALSE)))
stopifnot(length(intersect(c(prior_decisions$record_id,prior_v2_decisions$record_id,prior_v3_decisions$record_id,prior_v4_decisions$record_id),idx$record_id[alloc=="rotating_4"]))==0L)
prior_v5_decisions<-read.csv("prior_v5/decisions.csv",stringsAsFactors=FALSE)
stopifnot(nrow(prior_v5_decisions)==1000L,!anyDuplicated(prior_v5_decisions$record_id),!anyNA(prior_v5_decisions$llm_decision),setequal(prior_v5_decisions$record_id,idx$record_id[alloc %in% c("fixed","rotating_4")]),all(prior_v5_decisions$human_decision==idx$decision[match(prior_v5_decisions$record_id,idx$record_id)]),identical(allocation,read.csv("prior_v5/allocation.csv",stringsAsFactors=FALSE)))
# Extend the original allocation without reallocating any prior or validation record.
fixed6<-read.csv("prior_v6_fixed/decisions.csv",stringsAsFactors=FALSE)
stopifnot(nrow(fixed6)==500L,!anyDuplicated(fixed6$record_id),setequal(fixed6$record_id,allocation$record_id[alloc=="fixed"]),all(fixed6$human_decision==idx$decision[match(fixed6$record_id,idx$record_id)]),identical(allocation,read.csv("prior_v6_fixed/allocation.csv",stringsAsFactors=FALSE)))
stopifnot(identical(sha("user_input/workflow04_screening_prompt_v6.txt"),sha("prior_v6_fixed/prompt.txt")))
prior6<-read.csv("prior_v6_rotating/v6_combined_decisions.csv",stringsAsFactors=FALSE)
extended<-read.csv("prior_v6_rotating/allocation_extended.csv",stringsAsFactors=FALSE)
stopifnot(nrow(prior6)==1000L,!anyDuplicated(prior6$record_id),identical(extended$record_id,allocation$record_id),identical(extended$block,allocation$block),all(extended$set[allocation$set!="development_reserve"]==allocation$set[allocation$set!="development_reserve"]),sum(extended$set=="rotating_5")==500L,sum(extended$set=="development_reserve")==1163L,setequal(prior6$record_id,extended$record_id[extended$set %in% c("fixed","rotating_5")]),all(prior6$human_decision==idx$decision[match(prior6$record_id,idx$record_id)]))
pool<-which(extended$set=="development_reserve")
stopifnot(all(idx$block[pool]=="human_1"))
set.seed(cfg$rotating_6_seed)
fresh<-sample_strat(pool,500L)
stopifnot(length(fresh)==500L,!anyDuplicated(fresh),!any(idx$record_id[fresh] %in% c(prior_decisions$record_id,prior_v2_decisions$record_id,prior_v3_decisions$record_id,prior_v4_decisions$record_id,prior_v5_decisions$record_id,prior6$record_id)))
allocation_extended<-extended
allocation_extended$set[fresh]<-"rotating_6"
alloc<-allocation_extended$set
target<-which(alloc %in% cfg$v7_test_sets)
stopifnot(length(target)==1000L,sum(alloc=="fixed")==500L,sum(alloc=="rotating_6")==500L,sum(alloc=="development_reserve")==663L,identical(allocation_extended[-fresh,],extended[-fresh,]))
write.csv(allocation_extended,"outputs/allocation_extended.csv",row.names=FALSE)
write.csv(data.frame(record_id=idx$record_id[fresh],human_decision=idx$decision[fresh]),"outputs/rotating_6_sample.csv",row.names=FALSE)
write.csv(as.data.frame(table(alloc,idx$decision)),"diagnostics/allocation_counts_extended.csv",row.names=FALSE)
cat("PASS: 500 fixed + 500 previously unused rotating records; holdout unchanged\n")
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
stopifnot(length(records)==1000L,!anyDuplicated(vapply(records,function(x)x$id,character(1))),setequal(vapply(records,function(x)x$id,character(1)),idx$record_id[target]),all(vapply(records,function(x)x$view=="enriched",logical(1))))
set.seed(cfg$seed+1L);records<-records[sample.int(length(records))]
fields<-c("title","abstract","keywords","journal")
stopifnot(all(vapply(records,function(r)identical(names(r$data),fields),logical(1))))
fixture<-extract_fields(c("TY  - JOUR","TI  - Title","AB  - Abstract","KW  - Key","JF  - Journal name","PY  - 2026","LA  - English","ER  -"))
stopifnot(identical(names(fixture),fields),identical(unname(unlist(fixture)),c("Title","Abstract","Key","Journal name")),identical(extract_fields(c("TY  - JOUR","ER  -"))$journal,""))
coverage<-data.frame(field=fields,present=vapply(fields,function(f)sum(vapply(records,function(r)nzchar(r$data[[f]]),logical(1))),integer(1)))
coverage$missing<-length(records)-coverage$present
stopifnot(coverage$present[coverage$field=="journal"]>0)
write.csv(coverage,"diagnostics/metadata_coverage.csv",row.names=FALSE);print(coverage)
schema<-list(type="object",properties=list(decision=list(type="string",enum=c("include","exclude")),justification=list(type="string"),relevant_protocol=list(type="boolean")),required=c("decision","justification","relevant_protocol"),additionalProperties=FALSE)
make_body<-function(rec)list(model=cfg$model,store=FALSE,reasoning=list(effort=cfg$reasoning_effort),input=list(list(role="system",content=list(list(type="input_text",text=prompt))),list(role="user",content=list(list(type="input_text",text=toJSON(rec$data,auto_unbox=TRUE))))),text=list(verbosity="low",format=list(type="json_schema",name="livestock_screening",strict=TRUE,schema=schema)),max_output_tokens=cfg$max_output_tokens)
# Test payload locally before the first paid request.
b<-make_body(records[[1]]);stopifnot(identical(b$input[[1]]$content[[1]]$text,prompt),!any(c("decision","record_id","block","set") %in% names(records[[1]]$data)))
writeLines(toJSON(list(prompt_version=cfg$prompt_version,prompt_sha256=sha(cfg$prompt_path),model=cfg$model,reasoning_effort=cfg$reasoning_effort,initial_requests=2L*length(records),maximum_requests=3L*length(records),main_test_records=length(target),paired_abstract_records=0L),auto_unbox=TRUE,pretty=TRUE),"diagnostics/run_config.json")
file.copy(cfg$prompt_path,"outputs/prompt.txt")
file.copy("user_input/workflow04_screening_config_v7_standard.json","outputs/config.json")
# Standard API for approved development only. Every independent vote is its own request; never send earlier votes.
# Conservative upper bound: UTF-8 bytes of full JSON body plus 1024 input tokens,
# charged at the more expensive cache-write rate, and maximum output tokens.
# No assumed cache savings when authorising spend.
request_bound<-function(rec){
 body<-toJSON(make_body(rec),auto_unbox=TRUE)
 (nchar(body,type="bytes")+1024)*cfg$pricing$cache_write_per_million/1e6+
 cfg$max_output_tokens*cfg$pricing$output_per_million/1e6
}
# Count input tokens without inference, using the provider's input-token endpoint.
# If unavailable, retain the conservative byte bound, never an assumed token ratio.
count_input<-function(rec){
 body<-make_body(rec)
 payload<-body[c("model","input","text","reasoning")]
 response<-tryCatch(req_perform(request("https://api.openai.com/v1/responses/input_tokens")|>req_auth_bearer_token(key)|>req_body_json(payload,auto_unbox=TRUE)|>req_error(is_error=function(resp)FALSE)),error=function(e)NULL)
 if(is.null(response)||resp_status(response)!=200L)return(NA_real_)
 x<-resp_body_json(response,simplifyVector=TRUE)$input_tokens
 if(length(x)!=1L||!is.finite(x)||x<=0)NA_real_ else as.numeric(x)
}
# A single count of the common prompt plus longest record establishes a conservative
# token bound using exact common prompt count and byte upper bounds for record metadata.
empty_rec<-records[[1]];empty_rec$data<-lapply(empty_rec$data,function(x)"")
base_tokens<-count_input(empty_rec)
bounds<-vapply(records,function(rec){
 if(!is.finite(base_tokens))return(request_bound(rec))
 (base_tokens+nchar(toJSON(rec$data,auto_unbox=TRUE),type="bytes")+1024)*cfg$pricing$cache_write_per_million/1e6+cfg$max_output_tokens*cfg$pricing$output_per_million/1e6
},numeric(1))
cat("Common input token count:",base_tokens,"\n")
country_audit<-fromJSON("docs/workflow04_v4_verified_country_list.json")
country_line<-grep("^Afghanistan; ",strsplit(prompt,"\n",fixed=TRUE)[[1]],value=TRUE)
stopifnot(length(country_line)==1L)
country_entries<-strsplit(sub("[.]$","",country_line),"; ",fixed=TRUE)[[1]]
stopifnot(length(country_entries)==131L,!anyDuplicated(country_entries),identical(country_entries,as.character(country_audit$countries)),"Türkiye" %in% country_entries)
cat("PASS: exact 131-country list verified against source-derived reference\n")
prior_reservation<-fromJSON("prior_diagnostics/oneoff_authorisation.json")
stopifnot(is.finite(prior_reservation$total_reserved_usd),prior_reservation$total_reserved_usd<=cfg$prior_screening_spend_usd)
prior_v2_ledger<-fromJSON("prior_v2_archive/cost_ledger.json")
stopifnot(prior_v2_ledger$requests==2036L,is.finite(prior_v2_ledger$estimated_cost_upper_usd),prior_v2_ledger$estimated_cost_upper_usd>=0,prior_v2_ledger$estimated_cost_upper_usd+prior_v2_ledger$prior_spend_usd<=cfg$prior_screening_spend_usd)
prior_v3_ledger<-fromJSON("prior_v3_archive/cost_ledger.json")
stopifnot(prior_v3_ledger$requests==2024L,is.finite(prior_v3_ledger$estimated_cost_upper_usd),prior_v3_ledger$estimated_cost_upper_usd>=0,prior_v3_ledger$prior_spend_usd>=prior_v2_ledger$prior_spend_usd+prior_v2_ledger$estimated_cost_upper_usd,prior_v3_ledger$prior_spend_usd+prior_v3_ledger$estimated_cost_upper_usd<=cfg$prior_screening_spend_usd)
stopifnot(cfg$outstanding_batch_reserve_usd>=9.025)
cancelled<-fromJSON("cancelled_v4_archive/budget_preflight.json")
stopifnot(cancelled$ceiling_usd==26,cancelled$prior_spend_usd==cfg$prior_screening_spend_usd,cancelled$outstanding_batch_reserve_usd==cfg$outstanding_batch_reserve_usd)
cancelled_initial_max<-(cancelled$maximum_reserved_usd-cancelled$prior_spend_usd-cancelled$outstanding_batch_reserve_usd)*2/3
# Cancelled run never reached the third-vote stage; reserve all 2000 initial requests.
stopifnot(is.finite(cancelled_initial_max),cancelled_initial_max>0,cfg$cancelled_v4_initial_reserve_usd>=cancelled_initial_max)
prior_v4_ledger<-fromJSON("prior_v4_archive/cost_ledger.json")
stopifnot(prior_v4_ledger$requests==2025L,is.finite(prior_v4_ledger$estimated_cost_upper_usd),prior_v4_ledger$estimated_cost_upper_usd>=0,abs(prior_v4_ledger$prior_spend_usd-(cfg$prior_screening_spend_usd+cfg$cancelled_v4_initial_reserve_usd))<0.0001)
# Retain full previous reservations; add the verified V4 conservative cost estimate.
prior_v5_ledger<-fromJSON("prior_v5_archive/cost_ledger.json")
stopifnot(prior_v5_ledger$requests==2030L,is.finite(prior_v5_ledger$estimated_cost_upper_usd),prior_v5_ledger$estimated_cost_upper_usd>=0,abs(prior_v5_ledger$prior_spend_usd-(cfg$prior_screening_spend_usd+cfg$cancelled_v4_initial_reserve_usd+prior_v4_ledger$estimated_cost_upper_usd))<0.0001)
prior_total<-cfg$prior_screening_spend_usd+cfg$cancelled_v4_initial_reserve_usd+prior_v4_ledger$estimated_cost_upper_usd+prior_v5_ledger$estimated_cost_upper_usd
fixed_ledger<-fromJSON("prior_v6_fixed_archive/cost_ledger.json")
stopifnot(is.finite(fixed_ledger$estimated_cost_upper_usd),fixed_ledger$estimated_cost_upper_usd>=0,fixed_ledger$requests>=1000L,fixed_ledger$requests<=1500L,abs(fixed_ledger$prior_spend_usd-prior_total)<0.0001,fixed_ledger$maximum_reserved_usd<=cfg$budget_usd)
prior_total<-prior_total+fixed_ledger$estimated_cost_upper_usd
rot_ledger<-fromJSON("prior_v6_rotating_archive/cost_ledger.json")
stopifnot(is.finite(rot_ledger$estimated_cost_upper_usd),rot_ledger$estimated_cost_upper_usd>=0,rot_ledger$requests>=1000L,rot_ledger$requests<=1500L,abs(rot_ledger$prior_spend_usd-prior_total)<0.0001,rot_ledger$maximum_reserved_usd<=cfg$budget_usd)
prior_total<-prior_total+rot_ledger$estimated_cost_upper_usd
cat("Completed V6 fixed-sample conservative cost estimate USD:",fixed_ledger$estimated_cost_upper_usd,"\n")
cat("Completed V5 conservative cost estimate USD:",prior_v5_ledger$estimated_cost_upper_usd,"\n")
cat("Completed V4 cost estimate USD:",prior_v4_ledger$estimated_cost_upper_usd,"\n")
reserved<-prior_total+cfg$outstanding_batch_reserve_usd+3*sum(bounds)
cat("Cancelled V4 initial request reservation USD:",cfg$cancelled_v4_initial_reserve_usd,"\n")
stopifnot(is.finite(reserved),reserved<=cfg$budget_usd)
writeLines(toJSON(list(ceiling_usd=cfg$budget_usd,prior_spend_usd=prior_total,cancelled_v4_initial_reserve_usd=cfg$cancelled_v4_initial_reserve_usd,outstanding_batch_reserve_usd=cfg$outstanding_batch_reserve_usd,maximum_reserved_usd=reserved,cache_assumed_for_authorisation=FALSE,method="Conservative input byte bound plus output cap, up to three votes per record"),auto_unbox=TRUE,pretty=TRUE),"diagnostics/budget_preflight.json")
cat("Maximum reserved screening expenditure USD:",reserved,"\n")
# A Zenodo outage must not prevent the approved test. The mandatory Actions
# archive retains all outputs; a deferred Zenodo deposit must be reconciled.
new<-tryCatch(req_perform(zreq("https://zenodo.org/api/deposit/depositions")|>req_method("POST")|>req_body_json(list(metadata=list(title=paste("Livestock W04 V7 fixed and rotating_6 screening",Sys.getenv("GITHUB_RUN_ID")),upload_type="dataset",description="Restricted V7 screening decisions, allocation, batch IDs and cost ledger.",access_right="restricted",creators=list(list(name="ILRI Livestock Umbrella Review"))))))|>resp_body_json(simplifyVector=FALSE),error=function(e){
 cat("WARNING: Zenodo draft creation unavailable; archive locally and reconcile later.\n")
 cat(conditionMessage(e),"\n",file="diagnostics/deferred_archive_uploads.log",append=TRUE)
 NULL
})
writeLines(if(is.null(new))"DEFERRED" else as.character(new$id),"diagnostics/zenodo_draft_id.txt")
upload<-function(p){
 stopifnot(file.exists(p))
 if(is.null(new)){cat(basename(p),"\n",file="diagnostics/deferred_archive_uploads.log",append=TRUE);return(invisible(FALSE))}
 tryCatch({
  src<-p
  if(file.info(p)$size>5*1024^2 && !grepl("\\.gz$",p)){
   src<-paste0(p,".gz")
   if(!file.exists(src)||file.mtime(src)<file.mtime(p)){
    tmp<-tempfile(tmpdir=dirname(p))
    # Local compression is isolated from network connections; atomic rename.
    (function(){
     input_conn<-file(p,"rb");on.exit(close(input_conn),add=TRUE)
     output_conn<-gzfile(tmp,"wb",compression=6);on.exit(close(output_conn),add=TRUE)
     repeat{chunk<-readBin(input_conn,"raw",n=1024^2);if(!length(chunk))break;writeBin(chunk,output_conn)}
    })()
    stopifnot(file.rename(tmp,src))
   }
  }
  req_perform(zreq(paste0(new$links$bucket,"/",basename(src)))|>req_method("PUT")|>req_body_file(src)|>req_retry(max_tries=3,retry_on_failure=TRUE))
  invisible(TRUE)
 },error=function(e){
  cat("WARNING: Zenodo upload deferred for",basename(src),"; local copy retained for encrypted GitHub artifact.\n")
  cat(format(Sys.time(),tz="UTC"),basename(src),conditionMessage(e),"\n",file="diagnostics/deferred_archive_uploads.log",append=TRUE)
  invisible(FALSE)
 })
}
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
# Only the two known V1 provider batches may predate V2; reserve V1 in full.
known_v1<-c("batch_6b13d887a47c8190aa1510fd40a8a696","batch_6b13de0c36f08190840e79d89177230b")
prior_ids<-vapply(seen,function(x)x$id,character(1))
stopifnot(all(known_v1 %in% prior_ids))
v2_batches<-Filter(function(x)identical(x$metadata$prompt_version,"v2"),seen)
stopifnot(all(prior_ids %in% c(known_v1,vapply(v2_batches,function(x)x$id,character(1)))))
# Existing V2 requests must be resumed by matching the exact submitted payload.
cat("PASS: previous project batches reconciled; existing V2 batches:",length(v2_batches),"\n")
# Do not retry submission POSTs automatically: duplicate batches could incur cost.
id_of<-function(rec,v)paste(rec$id,rec$view,v,sep="_")
# Earlier V2 Batch is already superseded. Do not start or repeat any Batch.
# Retain its full reservation until the final provider usage is independently reconciled.
stopifnot(length(v2_batches)==1L,identical(v2_batches[[1]]$id,"batch_6b13f3e7e0748190ba21d0f3254d7530"))
cat("Earlier V2 Batch status:",v2_batches[[1]]$status,"; full prior reservation retained\n")
# Standard requests use identical approved bodies, one independent vote per call.
# Sequential waves bound concurrency; every completed wave is checkpointed.
batch_round<-function(indices,votes,label){
 reqs<-list()
 for(v in votes)for(i in indices)reqs[[length(reqs)+1L]]<-list(custom_id=id_of(records[[i]],v),method="POST",url="/v1/responses",body=make_body(records[[i]]))
 ids<-vapply(reqs,function(x)x$custom_id,character(1))
 stopifnot(!anyDuplicated(ids),length(ids)>0,all(indices %in% seq_along(records)),!anyDuplicated(indices),if(label=="initial_votes") identical(votes,1:2)&&length(ids)==2L*length(records) else length(votes)==1L&&votes %in% 1:3&&length(ids)<=length(records))
 p<-file.path("outputs",paste0(label,"_requests.jsonl"))
 writeLines(vapply(reqs,function(x)as.character(toJSON(x,auto_unbox=TRUE)),character(1)),p,useBytes=TRUE)
 if(label=="initial_votes"){
  stopifnot(length(ids)==2000L,all(vapply(reqs,function(q)identical(q$body$input[[1]]$content[[1]]$text,prompt),logical(1))))
  stopifnot(setequal(sub("_enriched_[12]$","",ids),idx$record_id[target]))
  cat("PASS: 2000 initial requests for 1000 records, exact approved V7 prompt\n")
 }
 outpath<-file.path("outputs",paste0(label,"_standard_responses.jsonl"))
 stopifnot(!file.exists(outpath))
 out<-list()
 # No automatic retry of paid POST: technical failure is handled by consensus.
 for(k in split(seq_along(reqs),ceiling(seq_along(reqs)/cfg$concurrency))){
  q<-lapply(reqs[k],function(x)api("/v1/responses")|>req_body_json(x$body,auto_unbox=TRUE)|>req_error(is_error=function(resp)FALSE))
  names(q)<-ids[k]
  ans<-req_perform_parallel(q,on_error="continue",max_active=cfg$concurrency)
  vals<-lapply(seq_along(ans),function(j){
   x<-ans[[j]];id<-ids[k[j]]
   if(!inherits(x,"httr2_response"))return(list(custom_id=id,error=list(code="transport_failure",message=conditionMessage(x))))
   body<-tryCatch(resp_body_json(x,simplifyVector=FALSE),error=function(e)list(error=list(code="invalid_json",message=conditionMessage(e))))
   list(custom_id=id,response=list(status_code=resp_status(x),body=body))
  })
  cat(paste(vapply(vals,function(x)as.character(toJSON(x,auto_unbox=TRUE,null="null")),character(1)),collapse="\n"),"\n",file=outpath,append=TRUE,sep="")
  out<-c(out,setNames(vals,ids[k]))
  if(length(out)%%100L==0L||length(out)==length(reqs)){
   cat(label,"responses archived locally:",length(out),"/",length(reqs),"\n");flush.console()
   upload(outpath)
  }
 }
 stopifnot(setequal(names(out),ids))
 out
}
`%||%` <- function(x,y) if(is.null(x)) y else x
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
self_test<-function(){
 mk<-function(d,f=FALSE)list(decision=d,technical_failure=f)
 i<-mk("include");e<-mk("exclude");f<-mk("uncertain",TRUE)
 stopifnot(!needs_third(i,i),needs_third(i,e),needs_third(i,f),consensus(list(i,i))=="include",consensus(list(i,e,e))=="exclude",consensus(list(i,f,i))=="include",consensus(list(i,f,e))=="uncertain",consensus(list(f,f,i))=="uncertain",isTRUE(parse_vote(list(response=list(status_code=400L,body=list(error=list(code="invalid_prompt")))))$technical_failure))
 cat("PASS: majority and technical-failure fixtures\n")
}
protocol_flag<-function(a){p<-vapply(a,function(x)if(isTRUE(x$technical_failure))NA else x$relevant_protocol,logical(1));if(any(p,na.rm=TRUE))TRUE else if(anyNA(p))NA else FALSE}
stopifnot(isTRUE(protocol_flag(list(list(relevant_protocol=TRUE),list(relevant_protocol=FALSE)))),identical(protocol_flag(list(list(relevant_protocol=FALSE),list(relevant_protocol=FALSE))),FALSE),is.na(protocol_flag(list(list(relevant_protocol=FALSE),list(technical_failure=TRUE)))))
self_test()
cat("PASS: protocol aggregation and payload checks; beginning authorised inference\n")
first<-batch_round(seq_along(records),1:2,"initial_votes")
v1<-lapply(records,function(x)parse_vote(first[[id_of(x,1)]]))
v2<-lapply(records,function(x)parse_vote(first[[id_of(x,2)]]))
all_initial<-c(v1,v2)
bad<-which(vapply(all_initial,function(x)isTRUE(x$technical_failure),logical(1)))
cat("Initial technical failures:",length(bad),"; substantive votes:",length(all_initial)-length(bad),"\n")
writeLines(vapply(seq_along(all_initial),function(i)as.character(toJSON(list(custom_id=if(i<=length(records))id_of(records[[i]],1) else id_of(records[[i-length(records)]],2),vote=all_initial[[i]]),auto_unbox=TRUE,null="null")),character(1)),"outputs/initial_parsed_votes.jsonl")
upload("outputs/initial_parsed_votes.jsonl")
disagree<-which(vapply(seq_along(records),function(i)needs_third(v1[[i]],v2[[i]]),logical(1)))
cat("Initial agreement:",length(records)-length(disagree),"/1000; third votes needed:",length(disagree),"\n");flush.console()
v3<-vector("list",length(records))
if(length(disagree)){
 third<-batch_round(disagree,3L,"tie_break_votes")
 for(i in disagree)v3[[i]]<-parse_vote(third[[id_of(records[[i]],3)]])
}
rows<-lapply(seq_along(records),function(i){
 a<-Filter(Negate(is.null),list(v1[[i]],v2[[i]],v3[[i]]))
 decision<-consensus(a)
 ds<-vapply(a,function(x)x$decision,character(1))
 reasons<-vapply(a[ds==decision],function(x)x$justification,character(1))
 list(record_id=records[[i]]$id,view=records[[i]]$view,decision=if(decision=="uncertain")NULL else decision,justification=if(decision=="uncertain")"Unresolved: fewer than two agreeing substantive votes." else paste(reasons,collapse=" | "),relevant_protocol=protocol_flag(a),votes=a,technical_failure_present=any(vapply(a,function(x)isTRUE(x$technical_failure),logical(1))))
})
path<-"outputs/screening_results.jsonl"
writeLines(vapply(rows,function(x)as.character(toJSON(x,auto_unbox=TRUE,null="null")),character(1)),path,useBytes=TRUE)
upload(path)
allvotes<-unlist(lapply(rows,function(x)x$votes),recursive=FALSE)
num<-function(x){if(is.null(x))0 else as.numeric(x)}
usage<-do.call(rbind,lapply(allvotes,function(x){
 u<-x$usage;if(is.null(u$input_tokens)||is.null(u$output_tokens))return(data.frame(input=0,cached=0,output=0,missing_usage=1L))
 data.frame(input=num(u$input_tokens),cached=num(u$input_tokens_details$cached_tokens),output=num(u$output_tokens),missing_usage=0L)
}))
# Conservative billed upper estimate: all non-cached tokens charged at cache-write rate.
cost<-sum((usage$input-usage$cached)*cfg$pricing$cache_write_per_million+usage$cached*cfg$pricing$cached_input_per_million+usage$output*cfg$pricing$output_per_million)/1e6+sum(usage$missing_usage)*max(bounds)
ledger<-list(requests=nrow(usage),input_tokens=sum(usage$input),cached_tokens=sum(usage$cached),output_tokens=sum(usage$output),cached_fraction_all_input=sum(usage$cached)/sum(usage$input),estimated_cost_upper_usd=cost,prior_spend_usd=prior_total,remaining_budget_usd=cfg$budget_usd-prior_total-cfg$outstanding_batch_reserve_usd-cost,third_votes=length(disagree),missing_usage_requests=sum(usage$missing_usage),maximum_reserved_usd=reserved)
writeLines(toJSON(ledger,auto_unbox=TRUE,pretty=TRUE),"diagnostics/cost_ledger.json");upload("diagnostics/cost_ledger.json")
stopifnot(cost<=reserved,cost+prior_total+cfg$outstanding_batch_reserve_usd<=cfg$budget_usd)
results<-rows
df<-do.call(rbind,lapply(results,function(v)data.frame(record_id=v$record_id,view=v$view,llm_decision=if(is.null(v$decision))NA_character_ else v$decision,justification=if(is.null(v$justification))NA_character_ else v$justification,relevant_protocol=v$relevant_protocol)))
j<-match(df$record_id,idx$record_id)
df$human_decision<-idx$decision[j];df$set<-alloc[j];df$abstract_recovered<-idx$abstract_recovered[j]
write.csv(df,"outputs/decisions.csv",row.names=FALSE)
metric<-function(z){
 ok<-!is.na(z$llm_decision);x<-z[ok,];tp<-sum(x$human_decision=="include"&x$llm_decision=="include");tn<-sum(x$human_decision=="exclude"&x$llm_decision=="exclude");fp<-sum(x$human_decision=="exclude"&x$llm_decision=="include");fn<-sum(x$human_decision=="include"&x$llm_decision=="exclude")
 n<-nrow(x);sens<-tp/(tp+fn);spec<-tn/(tn+fp);pr<-tp/(tp+fp);ag<-(tp+tn)/n;pe<-((tp+fn)*(tp+fp)+(tn+fp)*(tn+fn))/n^2
 data.frame(n=nrow(z),valid=n,TP=tp,TN=tn,FP=fp,FN=fn,sensitivity=sens,specificity=spec,balanced_accuracy=(sens+spec)/2,precision=pr,F1=2*tp/(2*tp+fp+fn),agreement=ag,kappa=(ag-pe)/(1-pe),human_inclusion_rate=(tp+fn)/n,llm_inclusion_rate=(tp+fp)/n)
}
stopifnot(nrow(df)==1000L,sum(df$set=="fixed")==500L,sum(df$set=="rotating_6")==500L,all(df$view=="enriched"))
m<-do.call(rbind,lapply(c(cfg$v7_test_sets,"combined"),function(s)cbind(set=s,metric(if(s=="combined")df else df[df$set==s,]))))
write.csv(m,"diagnostics/performance.csv",row.names=FALSE);print(m)
fixed<-df[df$set=="fixed",]
old<-prior6[match(fixed$record_id,prior6$record_id),]
stopifnot(identical(old$record_id,fixed$record_id))
paired<-data.frame(record_id=fixed$record_id,human_decision=fixed$human_decision,v6=old$llm_decision,v7=fixed$llm_decision,v7_justification=fixed$justification)
write.csv(paired,"outputs/fixed_v6_v7_comparison.csv",row.names=FALSE)
write.csv(as.data.frame(table(paired$v6,paired$v7,useNA="ifany")),"diagnostics/fixed_transitions.csv",row.names=FALSE)
write.csv(rbind(cbind(version="v6",metric(old)),cbind(version="v7",metric(fixed))),"diagnostics/fixed_performance_comparison.csv",row.names=FALSE)
flags<-df[!is.na(df$relevant_protocol)&df$relevant_protocol,]
flags$title<-vapply(flags$record_id,function(id)records[[match(id,vapply(records,function(x)x$id,character(1)))]]$data$title,character(1))
flags$journal<-vapply(flags$record_id,function(id)records[[match(id,vapply(records,function(x)x$id,character(1)))]]$data$journal,character(1))
write.csv(flags,"outputs/relevant_protocols.csv",row.names=FALSE)
write.csv(data.frame(flagged=nrow(flags),unresolved_flags=sum(is.na(df$relevant_protocol)),flagged_with_include=sum(flags$llm_decision=="include",na.rm=TRUE)),"diagnostics/protocol_counts.csv",row.names=FALSE)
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

# Readable, de-identified diagnostics; original metadata and stable IDs remain restricted.
dout<-data.frame(case=sprintf("V7-%04d",seq_len(nrow(df))),human_decision=df$human_decision,v7=df$llm_decision,model_justification=character(nrow(df)),stringsAsFactors=FALSE)
for(i in seq_len(nrow(df))){
 j<-match(df$record_id[i],vapply(records,function(x)x$id,character(1)))
 dout$model_justification[i]<-clean(df$justification[i],records[[j]]$data)
}
write.csv(dout,"diagnostics/v7_decisions_deidentified.csv",row.names=FALSE,fileEncoding="UTF-8")

for(p in c(list.files("outputs",full.names=TRUE),list.files("diagnostics",full.names=TRUE)))if(!basename(p) %in% c("run.log","deferred_archive_uploads.log")&&!grepl("\\.gz$",p))upload(p)
cat("V7 screening:",sum(!is.na(df$llm_decision)),"resolved;",sum(is.na(df$llm_decision)),"unresolved; validation and holdout untouched\n")
if(anyNA(df$llm_decision))cat("NOTE: unresolved records retained separately; performance based only on resolved records, not final validation.\n")
