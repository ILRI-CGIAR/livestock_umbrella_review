library(httr2)
library(jsonlite)
library(digest)
dir.create("outputs",showWarnings=FALSE)
dir.create("diagnostics",showWarnings=FALSE)
token <- Sys.getenv("ZENODO_ACCESS_TOKEN");stopifnot(nzchar(token))
zreq <- function(url){
  stopifnot(length(url)==1L,grepl("^https://zenodo\\.org/api/",url))
  request(url) |> req_auth_bearer_token(token) |> req_retry(max_tries=3) |> req_timeout(180)
}
base <- "https://zenodo.org/api/deposit/depositions/24831607"
dep <- req_perform(zreq(base)) |> resp_body_json(simplifyVector=FALSE)
fs <- dep$files
if(!length(fs)) fs <- req_perform(zreq(paste0(base,"/files"))) |> resp_body_json(simplifyVector=FALSE)
nm <- vapply(fs,function(f)if(is.null(f$filename))f$key else f$filename,character(1))
all_names <- c("1. Included and Excluded first 10%_4163.ris","1. Included and Excluded second 10%_4177.ris")
ex_names <- c("1. Excluded at title and abstract first 10%_3205.ris","1. Excluded at title and abstract second 10%_2991.ris")
un_names <- c(paste0("batch_",2:8,"_4157.ris"),"batch_9_4161.ris","HAL 80% remaining_41 records.ris")
expected <- c(all_names,ex_names,un_names)
stopifnot(!anyDuplicated(nm),setequal(nm[grepl("\\.ris$",nm,ignore.case=TRUE)],expected))
sha <- function(x)digest(x,algo="sha256")
norm <- function(x)tolower(trimws(gsub("[[:space:]]+"," ",enc2utf8(x))))
parse <- function(n){
  f <- fs[[match(n,nm)]]; p <- tempfile();on.exit(unlink(p))
  url<-f$links$download;if(is.null(url))url<-f$links$content
  req_perform(zreq(url),path=p)
  x <- readLines(p,warn=FALSE,encoding="UTF-8");x<-sub("^\ufeff","",x)
  s<-grep("^TY  -",x);e<-grep("^ER  -",x)
  stopifnot(length(s)>0,length(s)==length(e),all(s<e),all(e[-length(e)]<s[-1]))
  rec<-lapply(seq_along(s),function(i){
    z<-x[s[i]:e[i]];g<-cumsum(grepl("^[A-Z0-9]{2}  -",z))
    field<-function(tags){
      ix<-which(grepl(paste0("^(",paste(tags,collapse="|"),")  -"),z))
      v<-vapply(ix,function(j){a<-z[g==g[j]];a[1]<-sub("^[A-Z0-9]{2}  - *","",a[1]);trimws(paste(a,collapse=" "))},character(1))
      v[nzchar(v)]
    }
    first<-function(v)if(length(v))v[1] else ""
    title<-norm(first(field(c("TI","T1","CT"))))
    doi<-sub("^doi:\\s*","",sub("^https?://(dx\\.)?doi\\.org/","",norm(first(field("DO")))))
    year<-substr(first(field(c("PY","Y1","DA"))),1,4)
    authors<-norm(field(c("AU","A1")))
    ab<-field(c("AB","N2"))
    list(raw=z,source=n,row=i,sha=sha(z),title=title,doi=doi,year=year,authors=authors,has_abstract=any(nzchar(trimws(gsub("<[^>]+>|&nbsp;","",ab)))))
  })
  cat("Parsed",n,length(rec),"\n")
  list(records=rec,manifest=data.frame(file=n,rows=length(rec),sha256=digest(p,algo="sha256",file=TRUE,serialize=FALSE)))
}
src<-setNames(lapply(expected,parse),expected)
write.csv(do.call(rbind,lapply(src,function(x)x$manifest)),"diagnostics/source_manifest.csv",row.names=FALSE)
get<-function(n)src[[n]]$records
stopifnot(identical(as.integer(sapply(src,function(x)length(x$records))),c(4163L,4177L,3205L,2991L,rep(4157L,7),4161L,41L)))
reconcile<-function(a,b,block){
  av<-function(f)vapply(a,function(x)x[[f]],character(1))
  ah<-av("sha");at<-av("title");ad<-av("doi");ay<-av("year")
  aa<-vapply(a,function(x)paste(x$authors,collapse="|"),character(1))
  used<-rep(FALSE,length(a)); audit<-vector("list",length(b))
  for(i in seq_along(b)){
    q<-b[[i]]
    ix<-which(!used & ah==q$sha);method<-"identical_RIS"
    if(length(ix)!=1L){
      # Require independent bibliographic agreement, never a fuzzy match.
      ix<-which(!used & nzchar(q$doi) & ad==q$doi & nzchar(q$title) & at==q$title)
      method<-"exact_DOI_title"
    }
    if(length(ix)!=1L){
      ix<-which(!used & nzchar(q$title) & at==q$title & grepl("^[0-9]{4}$",q$year) & ay==q$year & length(q$authors)>0 & aa==paste(q$authors,collapse="|") & (!nzchar(q$doi)|!nzchar(ad)|ad==q$doi))
      method<-"exact_title_year_authors"
    }
    ok<-length(ix)==1L
    if(ok)used[ix]<-TRUE
    audit[[i]]<-data.frame(block=block,exclusion_row=i,complete_row=if(ok)ix else NA_integer_,method=if(ok)method else "unresolved_or_ambiguous",candidates=length(ix))
  }
  list(used=used,audit=do.call(rbind,audit))
}
aa<-lapply(all_names,get);bb<-lapply(ex_names,get)
matches<-lapply(1:2,function(i)reconcile(aa[[i]],bb[[i]],i))
audit<-do.call(rbind,lapply(matches,function(x)x$audit))
write.csv(audit,"outputs/exclusion_match_audit.csv",row.names=FALSE)
write.csv(as.data.frame(table(audit$block,audit$method)),"diagnostics/match_counts.csv",row.names=FALSE)
print(table(audit$block,audit$method))
stopifnot(!anyNA(audit$complete_row),sum(matches[[1]]$used)==3205L,sum(matches[[2]]$used)==2991L)
human<-unlist(aa,recursive=FALSE)
uns<-unlist(lapply(un_names,get),recursive=FALSE)
dec<-c(ifelse(matches[[1]]$used,"exclude","include"),ifelse(matches[[2]]$used,"exclude","include"),rep("unscreened",length(uns)))
rows<-c(human,uns)
block<-c(rep("human_1",length(aa[[1]])),rep("human_2",length(aa[[2]])),rep("unscreened",length(uns)))
index<-data.frame(record_id=vapply(rows,function(x)sha(list(x$source,x$row,x$sha)),character(1)),source_file=vapply(rows,function(x)x$source,character(1)),source_row=vapply(rows,function(x)x$row,integer(1)),raw_sha256=vapply(rows,function(x)x$sha,character(1)),block=block,decision=dec,has_abstract=vapply(rows,function(x)x$has_abstract,logical(1)))
stopifnot(!anyDuplicated(index$record_id),nrow(index)==41641L,identical(as.integer(table(factor(dec,levels=c("include","exclude","unscreened")))),c(2144L,6196L,33301L)))
# Detect exact duplicates across authoritative files; retain records, report them rather than silently deduplicate.
dup<-duplicated(index$raw_sha256)|duplicated(index$raw_sha256,fromLast=TRUE)
write.csv(index[dup,],"outputs/exact_duplicate_records.csv",row.names=FALSE)
write.csv(index,"outputs/record_index.csv",row.names=FALSE)
for(d in c("include","exclude","unscreened")){
  con<-file(paste0("outputs/",d,".ris"),"wt",encoding="UTF-8")
  for(i in which(dec==d))writeLines(c(rows[[i]]$raw,""),con,useBytes=TRUE)
  close(con)
  stopifnot(sum(grepl("^TY  -",readLines(paste0("outputs/",d,".ris"),warn=FALSE)))==sum(dec==d))
}
summary<-aggregate(cbind(records=rep(1L,nrow(index)),with_abstract=as.integer(index$has_abstract),missing_abstract=as.integer(!index$has_abstract))~block+decision,index,sum)
write.csv(summary,"diagnostics/corpus_summary.csv",row.names=FALSE);print(summary)
cat("Exact duplicated RIS entries in authoritative corpus:",sum(dup),"\n")
writeLines(toJSON(list(source_deposit=24831607,records=nrow(index),counts=as.list(table(dec)),exact_duplicate_entries=sum(dup),abstract_recovery_applied=FALSE,matched_exclusions=nrow(audit)),auto_unbox=TRUE,pretty=TRUE),"diagnostics/summary.json")
files<-list.files("outputs",full.names=TRUE)
write.csv(data.frame(file=basename(files),sha256=vapply(files,function(p)digest(p,algo="sha256",file=TRUE,serialize=FALSE),character(1))),"diagnostics/output_manifest.csv",row.names=FALSE)
new<-req_perform(zreq("https://zenodo.org/api/deposit/depositions") |> req_method("POST") |> req_body_json(list(metadata=list(title=paste("Livestock umbrella review original corpus partition",Sys.getenv("GITHUB_RUN_ID")),upload_type="dataset",description="Original RIS records separated by human decisions. No recovered abstracts applied.",access_right="restricted",creators=list(list(name="ILRI Livestock Umbrella Review")))))) |> resp_body_json(simplifyVector=FALSE)
cat("Partition draft ID:",new$id,"\n")
writeLines(as.character(new$id),"diagnostics/zenodo_draft_id.txt")
for(p in c(files,list.files("diagnostics",full.names=TRUE))){
  req_perform(zreq(paste0(new$links$bucket,"/",basename(p))) |> req_method("PUT") |> req_body_file(p))
}
cat("PASS: partition archived; no bibliographic recovery or LLM calls made\n")
