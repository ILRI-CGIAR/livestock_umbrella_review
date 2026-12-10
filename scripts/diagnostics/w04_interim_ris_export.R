library(digest)
library(httr2)
library(jsonlite)
dir.create("restricted",showWarnings=FALSE)
dir.create("diagnostics",showWarnings=FALSE)
sha<-function(p)digest(p,algo="sha256",file=TRUE,serialize=FALSE)
man<-read.csv("inputs/output_manifest.csv",stringsAsFactors=FALSE)
required<-c("record_index_enriched.csv",unlist(lapply(c("include","exclude","unscreened"),function(d)paste0(d,c("_original.ris","_enriched.ris")))))
stopifnot(all(required%in%man$file))
for(n in required)stopifnot(identical(sha(file.path("inputs",n)),man$sha256[match(n,man$file)]))
idx<-read.csv("inputs/record_index_enriched.csv",stringsAsFactors=FALSE)
d<-read.csv("checkpoint/canonical_v8_decisions.csv",stringsAsFactors=FALSE)
stopifnot(nrow(idx)==41641L,nrow(d)==41641L,!anyDuplicated(idx$record_id),!anyDuplicated(d$record_id),all(d$record_id%in%idx$record_id),!anyNA(d$production_decision),all(d$production_decision==d$llm_decision),all(d$production_decision%in%c("include","exclude")),identical(sha("checkpoint/prompt.txt"),sha("user_input/workflow04_screening_prompt_v8.txt")))
read_ris<-function(p){
 x<-readLines(p,warn=FALSE,encoding="UTF-8");s<-grep("^TY  -",x);e<-grep("^ER  -",x)
 stopifnot(length(s)==length(e),all(s<e),all(e[-length(e)]<s[-1]))
 lapply(seq_along(s),function(i)x[s[i]:e[i]])
}
old<-read.csv("previous/canonical_v8_decisions.csv",stringsAsFactors=FALSE)
stopifnot(nrow(old)==13340L,!anyDuplicated(old$record_id),all(old$record_id%in%d$record_id),identical(sha("previous/prompt.txt"),sha("checkpoint/prompt.txt")),all(old$production_decision==d$production_decision[match(old$record_id,d$record_id)]))
inc<-d$record_id[d$production_decision=="include"]
oldinc<-old$record_id[old$production_decision=="include"]
stopifnot(length(oldinc)==4059L,all(oldinc%in%inc))
flags<-read.csv("checkpoint/relevant_protocols.csv",stringsAsFactors=FALSE)
stopifnot(nrow(flags)==206L,!anyDuplicated(flags$record_id),all(flags$record_id%in%d$record_id))
write.csv(flags,"restricted/relevant_protocols.csv",row.names=FALSE)
file.copy("checkpoint/canonical_v8_decisions.csv","restricted/canonical_v8_decisions.csv",overwrite=FALSE)

out<-list();ids<-character()
for(dec in c("include","exclude","unscreened")){
 ix<-which(idx$decision==dec)
 orig<-read_ris(file.path("inputs",paste0(dec,"_original.ris")))
 enr<-read_ris(file.path("inputs",paste0(dec,"_enriched.ris")))
 stopifnot(length(ix)==length(orig),length(ix)==length(enr),all(vapply(orig,function(z)digest(z,algo="sha256"),character(1))==idx$raw_sha256[ix]))
 k<-which(idx$record_id[ix]%in%inc)
 out<-c(out,enr[k]);ids<-c(ids,idx$record_id[ix[k]])
}
stopifnot(length(out)==length(inc),!anyDuplicated(ids),setequal(ids,inc))
p<-"restricted/V8_included_final.ris"
writeLines(unlist(lapply(out,function(z)c(z,"")),use.names=FALSE),p,useBytes=TRUE)
stopifnot(identical(read_ris(p),out))
delta<-which(!ids%in%oldinc)
q<-"restricted/V8_included_incremental_after_stage2.ris"
writeLines(unlist(lapply(out[delta],function(z)c(z,"")),use.names=FALSE),q,useBytes=TRUE)
stopifnot(identical(read_ris(q),out[delta]),length(delta)==length(inc)-4059L,setequal(ids[delta],setdiff(inc,oldinc)))

write.csv(data.frame(record_id=ids,export_row=seq_along(ids)),"restricted/export_index.csv",row.names=FALSE)
write.csv(data.frame(checkpoint_run=48584138576,stage=8,screened=nrow(d),included=length(inc),incremental=length(delta),excluded=sum(d$production_decision=="exclude"),pending=nrow(idx)-nrow(d),sha256=sha(p),incremental_sha256=sha(q)),"diagnostics/export_summary.csv",row.names=FALSE)
print(read.csv("diagnostics/export_summary.csv"))
token<-Sys.getenv("ZENODO_ACCESS_TOKEN")
stopifnot(nzchar(token))
zreq<-function(url){stopifnot(grepl("^https://zenodo[.]org/api/",url));request(url)|>req_auth_bearer_token(token)|>req_timeout(180)}
draft<-req_perform(zreq("https://zenodo.org/api/deposit/depositions")|>req_method("POST")|>req_body_json(list(metadata=list(title="Livestock umbrella review: final V8 inclusions and incremental RIS",upload_type="dataset",description="Restricted final title and abstract screening inclusions and incremental RIS excluding the 4059 previously exported inclusions. Not full-text eligibility decisions.",access_right="restricted",creators=list(list(name="ILRI Livestock Umbrella Review"))))))|>resp_body_json(simplifyVector=FALSE)
stopifnot(length(draft$id)==1L,identical(draft$metadata$access_right,"restricted"),!isTRUE(draft$submitted))
writeLines(as.character(draft$id),"diagnostics/zenodo_draft_id.txt")
cat("Restricted unpublished Zenodo draft:",draft$id,"\n")
for(f in c(p,q)){
 r<-req_perform(zreq(paste0(draft$links$bucket,"/",basename(f)))|>req_method("PUT")|>req_body_file(f))
 remote<-resp_body_json(r,simplifyVector=FALSE)
 stopifnot(isTRUE(as.numeric(remote$size)==file.info(f)$size),identical(tolower(remote$checksum),paste0("md5:",unname(tools::md5sum(f)))))
 cat("Verified upload:",basename(f),"\n")
}
cat("PASS: both RIS files uploaded and checksum verified. Draft NOT published. https://zenodo.org/uploads/",draft$id,"\n",sep="")
