library(httr2)
library(jsonlite)
library(digest)
dir.create("outputs",showWarnings=FALSE)
dir.create("diagnostics",showWarnings=FALSE)
dir.create("inputs",showWarnings=FALSE)
sha <- function(x) digest(x,algo="sha256")
file_sha <- function(p) digest(p,algo="sha256",file=TRUE,serialize=FALSE)
read_ris <- function(p){
  x<-readLines(p,warn=FALSE,encoding="UTF-8")
  s<-grep("^TY  -",x);e<-grep("^ER  -",x)
  stopifnot(length(s)==length(e),length(s)>0L,all(s<e),all(e[-length(e)]<s[-1]))
  lapply(seq_along(s),function(i)x[s[i]:e[i]])
}
has_ab <- function(z){
  g<-cumsum(grepl("^[A-Z0-9]{2}  -",z))
  vals<-vapply(which(grepl("^(AB|N2)  -",z)),function(j){
    a<-z[g==g[j]];a[1]<-sub("^[A-Z0-9]{2}  - *","",a[1]);trimws(paste(a,collapse=" "))
  },character(1))
  any(nzchar(trimws(gsub("<[^>]+>|&nbsp;","",vals))))
}
insert_ab <- function(z,a){
  stopifnot(!has_ab(z),length(a)==1L,!is.na(a),nzchar(trimws(a)),!grepl("[\r\n]",a))
  append(z,paste0("AB  - ",a),after=length(z)-1L)
}
remove_inserted <- function(z)z[-(length(z)-1L)]
self_test <- function(){
  z<-c("TY  - JOUR","AU  - A","AU  - B","TI  - Example","AB  - ","N1  - Note","continuation","ZZ  - Unknown field","ER  -")
  a<-insert_ab(z,"Recovered abstract")
  stopifnot(identical(remove_inserted(a),z),has_ab(a),!has_ab(z))
  stopifnot(inherits(try(insert_ab(a,"Other abstract"),silent=TRUE),"try-error"))
  stopifnot(inherits(try(insert_ab(z,"a\nER  -"),silent=TRUE),"try-error"))
  cat("PASS: reversible insertion preserves every original RIS line, repeated tags and unknown fields\n")
}
self_test()
token<-Sys.getenv("ZENODO_ACCESS_TOKEN");stopifnot(nzchar(token))
zreq<-function(url){
  stopifnot(length(url)==1L,grepl("^https://zenodo\\.org/api/",url))
  request(url)|>req_auth_bearer_token(token)|>req_retry(max_tries=3)|>req_timeout(180)
}
get_files<-function(id){
  base<-paste0("https://zenodo.org/api/deposit/depositions/",id)
  d<-req_perform(zreq(base))|>resp_body_json(simplifyVector=FALSE)
  f<-d$files
  if(!length(f)) f<-req_perform(zreq(paste0(base,"/files")))|>resp_body_json(simplifyVector=FALSE)
  nm<-vapply(f,function(x)if(is.null(x$filename))x$key else x$filename,character(1))
  stopifnot(!anyDuplicated(nm));setNames(f,nm)
}
download<-function(fs,n){
  stopifnot(n %in% names(fs))
  f<-fs[[n]];url<-f$links$download;if(is.null(url))url<-f$links$content
  p<-file.path("inputs",n);req_perform(zreq(url),path=p);p
}
base_files<-get_files(24857630)
patch_files<-get_files(24843160)
names0<-c("include.ris","exclude.ris","unscreened.ris","record_index.csv","output_manifest.csv","exclusion_match_audit.csv","source_manifest.csv")
for(n in names0)download(base_files,n)
for(n in c("abstract_patch.jsonl","abstract_audit.jsonl","summary.json"))download(patch_files,n)
man<-read.csv("inputs/output_manifest.csv",stringsAsFactors=FALSE)
verify<-intersect(names0,man$file)
stopifnot(all(c("include.ris","exclude.ris","unscreened.ris","record_index.csv","exclusion_match_audit.csv") %in% verify))
stopifnot(all(vapply(file.path("inputs",verify),file_sha,character(1))==man$sha256[match(verify,man$file)]))
idx<-read.csv("inputs/record_index.csv",stringsAsFactors=FALSE)
stopifnot(nrow(idx)==41641L,!anyDuplicated(idx$record_id),sum(!idx$has_abstract)==1058L)
key<-function(f,r)paste(f,r,sep="\t")
ik<-key(idx$source_file,idx$source_row);stopifnot(!anyDuplicated(ik))
p<-lapply(readLines("inputs/abstract_patch.jsonl",warn=FALSE,encoding="UTF-8"),fromJSON,simplifyVector=FALSE)
stopifnot(length(p)==373L)
patch<-data.frame(source_file=vapply(p,function(x)x$file,character(1)),source_row=vapply(p,function(x)as.integer(x$row),integer(1)),raw_sha256=vapply(p,function(x)x$raw_sha256,character(1)),doi=vapply(p,function(x)x$doi,character(1)),abstract_recovered=vapply(p,function(x)x$abstract,character(1)),abstract_provider=vapply(p,function(x)x$provider,character(1)),stringsAsFactors=FALSE)
pk<-key(patch$source_file,patch$source_row);stopifnot(!anyDuplicated(pk))
mi<-match(pk,ik)
# Exclusion exports duplicate the authoritative complete human batches. Validate
# their corresponding recovery against the authoritative record, not their RIS hash.
ea<-read.csv("inputs/exclusion_match_audit.csv",stringsAsFactors=FALSE)
exnames<-c("1. Excluded at title and abstract first 10%_3205.ris","1. Excluded at title and abstract second 10%_2991.ris")
fullnames<-c("1. Included and Excluded first 10%_4163.ris","1. Included and Excluded second 10%_4177.ris")
direct<-!is.na(mi)
stopifnot(all(patch$raw_sha256[direct]==idx$raw_sha256[mi[direct]]))
for(j in which(!direct)){
  b<-match(patch$source_file[j],exnames);stopifnot(!is.na(b))
  row<-ea$complete_row[ea$block==b&ea$exclusion_row==patch$source_row[j]]
  stopifnot(length(row)==1L,!is.na(row))
  mi[j]<-match(key(fullnames[b],row),ik)
  stopifnot(!is.na(mi[j]),idx$decision[mi[j]]=="exclude")
}
stopifnot(!anyNA(mi))
# Require consistency for repeated recoveries of the same authoritative record.
# Prefer direct recovery; retain all original patch entries in the archive.
patch$record_id<-idx$record_id[mi]
patch$direct_source<-direct
patch$original_has_abstract<-idx$has_abstract[mi]
groups<-split(seq_len(nrow(patch)),patch$record_id)
conflicts<-vapply(groups,function(j)length(unique(patch$abstract_recovered[j]))>1L,logical(1))
write.csv(patch[patch$record_id %in% names(groups)[conflicts],],"outputs/conflicting_recoveries.csv",row.names=FALSE)
stopifnot(!any(conflicts))
chosen<-vapply(groups,function(j)j[order(!direct[j])][1],integer(1))
overlay<-patch[chosen,]
overlay<-overlay[!overlay$original_has_abstract,]
overlay$authoritative_raw_sha256<-idx$raw_sha256[match(overlay$record_id,idx$record_id)]
overlay$recovery_deposit<-24843160L
stopifnot(!anyDuplicated(overlay$record_id))
write.csv(overlay,"outputs/abstract_overlay.csv",row.names=FALSE,fileEncoding="UTF-8")
write.csv(patch,"outputs/complete_patch_mapping.csv",row.names=FALSE,fileEncoding="UTF-8")
# Preserve original RIS files byte-for-byte and produce a separate enriched view.
idx$abstract_recovered<-idx$record_id %in% overlay$record_id
idx$abstract_source<-ifelse(idx$has_abstract,"original",ifelse(idx$abstract_recovered,"recovered","missing"))
idx$has_abstract_enriched<-idx$has_abstract|idx$abstract_recovered
idx$abstract_provider<-overlay$abstract_provider[match(idx$record_id,overlay$record_id)]
for(d in c("include","exclude","unscreened")){
  src<-file.path("inputs",paste0(d,".ris"))
  orig<-file.path("outputs",paste0(d,"_original.ris"))
  stopifnot(file.copy(src,orig),identical(file_sha(src),file_sha(orig)))
  z<-read_ris(src);ix<-which(idx$decision==d)
  stopifnot(length(z)==length(ix),all(vapply(z,sha,character(1))==idx$raw_sha256[ix]),all(vapply(z,has_ab,logical(1))==idx$has_abstract[ix]))
  applied<-match(idx$record_id[ix],overlay$record_id)
  out<-file.path("outputs",paste0(d,"_enriched.ris"))
  con<-file(out,"wt",encoding="UTF-8")
  for(k in seq_along(z)){
    q<-z[[k]]
    if(!is.na(applied[k])){
      a<-overlay$abstract_recovered[applied[k]]
      # Validate the DOI independently for patches originating in overlapping exclusion exports.
      rawdoi<-sub("^DO  - *","",grep("^DO  -",q,value=TRUE))
      normdoi<-function(x){x<-tolower(trimws(x));x<-sub("^https?://(dx\\.)?doi\\.org/","",x);x<-sub("^doi:\\s*","",x);sub("[[:space:][:punct:]]+$","",x)}
      stopifnot(any(normdoi(rawdoi)==overlay$doi[applied[k]]))
      q<-insert_ab(q,a)
    }
    writeLines(c(q,""),con,useBytes=TRUE)
  }
  close(con)
  v<-read_ris(out)
  stopifnot(length(v)==length(z))
  restored<-v
  for(k in which(!is.na(applied)))restored[[k]]<-remove_inserted(v[[k]])
  stopifnot(all(vapply(restored,sha,character(1))==idx$raw_sha256[ix]),all(vapply(v,has_ab,logical(1))==idx$has_abstract_enriched[ix]))
  cat("PASS:",d,length(z),"records; recovered",sum(!is.na(applied)),"; original lines verified by SHA256\n")
}
write.csv(idx,"outputs/record_index_enriched.csv",row.names=FALSE)
for(n in c("record_index.csv","exclusion_match_audit.csv","source_manifest.csv","abstract_patch.jsonl","abstract_audit.jsonl"))stopifnot(file.copy(file.path("inputs",n),file.path("outputs",n)))
summary<-aggregate(cbind(records=rep(1L,nrow(idx)),original_abstracts=as.integer(idx$has_abstract),recovered=as.integer(idx$abstract_recovered),enriched_abstracts=as.integer(idx$has_abstract_enriched),remaining_missing=as.integer(!idx$has_abstract_enriched))~block+decision,idx,sum)
write.csv(summary,"diagnostics/abstract_coverage.csv",row.names=FALSE);print(summary)
cat("Recovery entries:",nrow(patch),"; authoritative recovered:",nrow(overlay),"; overlap entries:",sum(!direct),"\n")
writeLines(toJSON(list(original_deposit=24857630,recovery_deposit=24843160,records=nrow(idx),original_missing=sum(!idx$has_abstract),recovered=nrow(overlay),remaining_missing=sum(!idx$has_abstract_enriched),all_original_fields_preserved=TRUE,decisions_unchanged=TRUE,rollback="Use *_original.ris or disable recovered abstract overlay."),auto_unbox=TRUE,pretty=TRUE),"diagnostics/summary.json")
files<-list.files("outputs",full.names=TRUE)
write.csv(data.frame(file=basename(files),sha256=vapply(files,file_sha,character(1))),"diagnostics/output_manifest.csv",row.names=FALSE)
new<-req_perform(zreq("https://zenodo.org/api/deposit/depositions")|>req_method("POST")|>req_body_json(list(metadata=list(title=paste("Livestock umbrella review reversible abstract enrichment",Sys.getenv("GITHUB_RUN_ID")),upload_type="dataset",description="Immutable original RIS corpus, reversible abstract overlay, enriched RIS views and validation manifests.",access_right="restricted",creators=list(list(name="ILRI Livestock Umbrella Review"))))))|>resp_body_json(simplifyVector=FALSE)
writeLines(as.character(new$id),"diagnostics/zenodo_draft_id.txt");cat("Enriched draft ID:",new$id,"\n")
for(f in c(files,setdiff(list.files("diagnostics",full.names=TRUE),"diagnostics/run.log")))req_perform(zreq(paste0(new$links$bucket,"/",basename(f)))|>req_method("PUT")|>req_body_file(f))
cat("PASS: reversible enriched corpus archived; no bibliographic or LLM API requests\n")
