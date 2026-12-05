library(httr2)
library(jsonlite)
library(digest)
dir.create("outputs",showWarnings=FALSE);dir.create("diagnostics",showWarnings=FALSE);dir.create("inputs",showWarnings=FALSE)
cfg<-fromJSON("user_input/workflow04_screening_config.json")
prompt<-paste(readLines(cfg$prompt_path,warn=FALSE,encoding="UTF-8"),collapse="\n")
sha<-function(p)digest(p,algo="sha256",file=TRUE,serialize=FALSE)
key<-Sys.getenv("OPENAI_API_KEY");token<-Sys.getenv("ZENODO_ACCESS_TOKEN")
stopifnot(nzchar(key),nzchar(token))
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
target<-which(alloc %in% c("fixed","rotating_1"))
# Extra paired comparison uses only recovered records in development block, not validation.
affected<-which(idx$block=="human_1"&idx$abstract_recovered)
target_enriched<-union(target,affected)
records<-list()
for(dec in c("include","exclude")){
 ix<-which(idx$decision==dec)
 orig<-read_ris(file.path("inputs",paste0(dec,"_original.ris")))
 enr<-read_ris(file.path("inputs",paste0(dec,"_enriched.ris")))
 stopifnot(length(ix)==length(orig),length(ix)==length(enr),all(vapply(orig,function(z)digest(z,algo="sha256"),character(1))==idx$raw_sha256[ix]))
 for(k in which(ix %in% target_enriched)){
  i<-ix[k];records[[length(records)+1L]]<-list(id=idx$record_id[i],view="enriched",data=extract_fields(enr[[k]]))
 }
 for(k in which(ix %in% affected)){
  i<-ix[k];records[[length(records)+1L]]<-list(id=idx$record_id[i],view="original",data=extract_fields(orig[[k]]))
 }
}
stopifnot(length(records)==length(target_enriched)+length(affected))
set.seed(cfg$seed+1L);records<-records[sample.int(length(records))]
schema<-list(type="object",properties=list(decision=list(type="string",enum=c("include","exclude")),justification=list(type="string")),required=c("decision","justification"),additionalProperties=FALSE)
make_body<-function(rec)list(model=cfg$model,store=FALSE,reasoning=list(effort=cfg$reasoning_effort),input=list(list(role="system",content=list(list(type="input_text",text=prompt))),list(role="user",content=list(list(type="input_text",text=toJSON(rec$data,auto_unbox=TRUE))))),text=list(verbosity="low",format=list(type="json_schema",name="livestock_screening",strict=TRUE,schema=schema)),max_output_tokens=2048)
# Test payload locally before the first paid request.
b<-make_body(records[[1]]);stopifnot(identical(b$input[[1]]$content[[1]]$text,prompt),!any(c("decision","record_id","block","set") %in% names(records[[1]]$data)))
writeLines(toJSON(list(prompt_version=cfg$prompt_version,prompt_sha256=sha(cfg$prompt_path),model=cfg$model,reasoning_effort=cfg$reasoning_effort,requests=length(records),main_test_records=length(target),paired_abstract_records=length(affected)),auto_unbox=TRUE,pretty=TRUE),"diagnostics/run_config.json")
file.copy(cfg$prompt_path,"outputs/prompt.txt")
file.copy("user_input/workflow04_screening_config.json","outputs/config.json")
# Restricted checkpoint draft; incrementally retain raw results, including failures.
new<-req_perform(zreq("https://zenodo.org/api/deposit/depositions")|>req_method("POST")|>req_body_json(list(metadata=list(title=paste("Livestock W04 V1 prompt development",Sys.getenv("GITHUB_RUN_ID")),upload_type="dataset",description="Restricted screening development decisions and reproducible allocation.",access_right="restricted",creators=list(list(name="ILRI Livestock Umbrella Review"))))))|>resp_body_json(simplifyVector=FALSE)
writeLines(as.character(new$id),"diagnostics/zenodo_draft_id.txt");cat("Screening draft ID:",new$id,"\n")
upload<-function(p)req_perform(zreq(paste0(new$links$bucket,"/",basename(p)))|>req_method("PUT")|>req_body_file(p))
upload("outputs/allocation.csv");upload("outputs/prompt.txt");upload("outputs/config.json")
output_text<-function(resp){
 a<-unlist(lapply(Filter(function(x)identical(x$type,"message"),resp$output),function(x)x$content),recursive=FALSE)
 b<-Filter(function(x)identical(x$type,"output_text"),a)
 stopifnot(length(b)==1L);b[[1]]$text
}
run_one<-function(rec){
 tryCatch({
  resp<-request("https://api.openai.com/v1/responses")|>req_auth_bearer_token(key)|>req_body_json(make_body(rec),auto_unbox=TRUE)|>req_timeout(120)|>req_retry(max_tries=3)|>req_perform()|>resp_body_json(simplifyVector=FALSE)
  stopifnot(identical(resp$status,"completed"))
  p<-fromJSON(output_text(resp))
  stopifnot(length(p$decision)==1L,p$decision %in% c("include","exclude"),length(p$justification)==1L,nzchar(p$justification))
  list(record_id=rec$id,view=rec$view,decision=p$decision,justification=p$justification,model=resp$model,usage=resp$usage,response_id=resp$id,error=NULL)
 },error=function(e)list(record_id=rec$id,view=rec$view,decision=NULL,justification=NULL,error=substr(conditionMessage(e),1,250)))
}
path<-"outputs/screening_results.jsonl"
results<-list();failures<-0L
for(i in seq_along(records)){
 v<-run_one(records[[i]]);results[[i]]<-v
 cat(toJSON(v,auto_unbox=TRUE,null="null"),"\n",file=path,append=TRUE,sep="")
 if(is.null(v$decision))failures<-failures+1L else failures<-0L
 if(i==1L||i%%25L==0L||i==length(records)||failures>=3L){
  upload(path);cat("Processed",i,"of",length(records),"; consecutive errors",failures,"\n")
 }
 if(failures>=3L)stop("Three consecutive technical failures; partial results preserved")
}
df<-do.call(rbind,lapply(results,function(v)data.frame(record_id=v$record_id,view=v$view,llm_decision=if(is.null(v$decision))NA_character_ else v$decision,justification=if(is.null(v$justification))NA_character_ else v$justification)))
j<-match(df$record_id,idx$record_id)
df$human_decision<-idx$decision[j];df$set<-alloc[j];df$abstract_recovered<-idx$abstract_recovered[j]
write.csv(df,"outputs/decisions.csv",row.names=FALSE)
metric<-function(z){
 ok<-!is.na(z$llm_decision);x<-z[ok,];tp<-sum(x$human_decision=="include"&x$llm_decision=="include");tn<-sum(x$human_decision=="exclude"&x$llm_decision=="exclude");fp<-sum(x$human_decision=="exclude"&x$llm_decision=="include");fn<-sum(x$human_decision=="include"&x$llm_decision=="exclude")
 n<-nrow(x);sens<-tp/(tp+fn);spec<-tn/(tn+fp);pr<-tp/(tp+fp);ag<-(tp+tn)/n;pe<-((tp+fn)*(tp+fp)+(tn+fp)*(tn+fn))/n^2
 data.frame(n=nrow(z),valid=n,TP=tp,TN=tn,FP=fp,FN=fn,sensitivity=sens,specificity=spec,balanced_accuracy=(sens+spec)/2,precision=pr,F1=2*tp/(2*tp+fp+fn),agreement=ag,kappa=(ag-pe)/(1-pe),human_inclusion_rate=(tp+fn)/n,llm_inclusion_rate=(tp+fp)/n)
}
m<-do.call(rbind,lapply(c("fixed","rotating_1"),function(s)cbind(set=s,metric(df[df$set==s&df$view=="enriched",]))))
write.csv(m,"diagnostics/performance.csv",row.names=FALSE);print(m)
pair<-df[df$record_id %in% idx$record_id[affected],]
write.csv(pair,"outputs/paired_abstract_comparison.csv",row.names=FALSE)
for(p in c(list.files("outputs",full.names=TRUE),list.files("diagnostics",full.names=TRUE)))if(basename(p)!="run.log")upload(p)
stopifnot(all(!is.na(df$llm_decision)))
cat("PASS: V1 development screening completed; validation and holdout untouched\n")
