suppressPackageStartupMessages({library(httr2);library(jsonlite);library(stringdist);library(digest)})
source("R/w02_recovery_helpers.R")
token <- Sys.getenv("ZENODO_ACCESS_TOKEN")
stopifnot(nzchar(token))
scopus_key <- Sys.getenv("SCOPUS_API_TOKEN")
scopus_insttoken <- Sys.getenv("SCOPUS_INSTTOKEN")
sd_key <- scopus_key
sd_inst <- scopus_insttoken
oa_key <- Sys.getenv("OPENALEX_API_KEY")

lens_key <- Sys.getenv("LENS_API_TOKEN")
max_rate_limit_wait <- 30
zreq <- function(url) {
  stopifnot(grepl("^https://zenodo\\.org/api/",url))
  request(url) |> req_auth_bearer_token(token) |> req_timeout(180) |> req_retry(max_tries=3)
}
base <- "https://zenodo.org/api/deposit/depositions/24831607"
dep <- req_perform(zreq(base)) |> resp_body_json(simplifyVector=FALSE)
fs <- dep$files
if (!length(fs)) fs <- req_perform(zreq(paste0(base,"/files"))) |> resp_body_json(simplifyVector=FALSE)
names_f <- vapply(fs,function(f) f$filename %||% f$key,character(1))
use <- which(grepl("\\.ris$",names_f,ignore.case=TRUE))
stopifnot(length(use)>=9L,!anyDuplicated(names_f))
expected <- c(paste0("batch_",2:8,"_4157.ris"),"batch_9_4161.ris","HAL 80% remaining_41 records.ris")
stopifnot(all(expected %in% names_f))
parse <- function(p,n) {
  x <- readLines(p,warn=FALSE,encoding="UTF-8")
  x <- sub("^\ufeff","",x)
  s <- grep("^TY  -",x); e <- grep("^ER  -",x)
  stopifnot(length(s)>0,length(s)==length(e),all(s<e),all(e[-length(e)]<s[-1]))
  lapply(seq_along(s),function(i){
    z <- x[s[i]:e[i]]
    g <- cumsum(grepl("^[A-Z0-9]{2}  -",z))
    field <- function(tags) {
      ix <- which(grepl(paste0("^(",paste(tags,collapse="|"),")  -"),z))
      v <- vapply(ix,function(j){a<-z[g==g[j]];a[1]<-sub("^[A-Z0-9]{2}  - *","",a[1]);trimws(paste(a,collapse=" "))},character(1))
      v[nzchar(v)]
    }
    ab <- field(c("AB","N2")); title <- field(c("TI","T1","CT")); doi <- field("DO")
    list(file=n,row=i,title=clean_text(title),doi=norm_doi(doi),abstract=clean_abstract(ab),raw_sha256=digest(z,algo="sha256"))
  })
}
rows <- list()
for(i in use){
  f <- fs[[i]]; p <- tempfile()
  req_perform(zreq(f$links$download %||% f$links$content),path=p)
  a <- parse(p,names_f[i]); unlink(p)
  cat("Source:",names_f[i],"records:",length(a),"missing:",sum(vapply(a,function(r)is.null(r$abstract),logical(1))),"\n")
  rows <- c(rows,a)
}
getjson <- function(req) {
  z <- perform_retry(req)
  if(resp_status(z$resp)>=400) return(list(status=resp_status(z$resp),data=NULL))
  list(status=resp_status(z$resp),data=resp_body_json(z$resp,simplifyVector=FALSE))
}
lookup <- function(provider,r) {
  d <- r$doi
  if(provider=="europe_pmc") return(epmc_lookup(d))
  if(provider=="scopus") return(scopus_lookup(d))
  if(provider=="sciencedirect"){
    req <- request(paste0("https://api.elsevier.com/content/article/doi/",URLencode(d,reserved=TRUE))) |> req_url_query(view="META_ABS") |> req_headers(Accept="application/json","X-ELS-APIKey"=sd_key)
    if(nzchar(sd_inst)) req <- req |> req_headers("X-ELS-Insttoken"=sd_inst)
    z <- getjson(req); h <- z$data[["full-text-retrieval-response"]][["coredata"]]
    return(list(status=z$status,title=clean_text(h[["dc:title"]]),returned_doi=norm_doi(h[["prism:doi"]]),abstract=clean_abstract(h[["dc:description"]])))
  }
  if(provider=="crossref"){
    z <- getjson(request(paste0("https://api.crossref.org/works/",URLencode(d,reserved=TRUE))))
    h <- z$data$message
    return(list(status=z$status,title=clean_text(h$title),returned_doi=norm_doi(h$DOI),abstract=clean_abstract(h$abstract)))
  }
  if(provider=="openalex"){
    req <- request(paste0("https://api.openalex.org/works/https://doi.org/",d))
    if(nzchar(oa_key)) req<-req |> req_url_query(api_key=oa_key)
    z <- getjson(req); h<-z$data; ix<-h$abstract_inverted_index
    a<-NULL
    if(length(ix)){ pos<-unlist(ix,use.names=FALSE); words<-rep(names(ix),lengths(ix)); a<-paste(words[order(pos)],collapse=" ") }
    return(list(status=z$status,title=clean_text(h$title),returned_doi=norm_doi(h$doi),abstract=clean_abstract(a)))
  }
  stop("Unknown provider")
}
missing <- which(vapply(rows,function(r)is.null(r$abstract),logical(1)))
providers <- c("europe_pmc","crossref","openalex",if(nzchar(scopus_key)&&nzchar(scopus_insttoken))"scopus",if(nzchar(sd_key))"sciencedirect")
cat("Enabled providers:",paste(providers,collapse=", "),"\n")
cache <- new.env(hash=TRUE,parent=emptyenv())
patch <- list(); audit <- list(); blocked <- character()
fingerprint <- digest(list(rows=lapply(rows,function(r)r$raw_sha256),providers=providers,version=2L),algo="sha256")
checkpoint_title <- paste("Livestock Umbrella Review W02 recovery",fingerprint)
deposits <- req_perform(zreq("https://zenodo.org/api/deposit/depositions") |> req_url_query(q=paste0('title:"',checkpoint_title,'"'),size=100)) |> resp_body_json(simplifyVector=FALSE)
matches <- Filter(function(d) identical(d$metadata$title,checkpoint_title)&&!isTRUE(d$submitted),deposits)
stopifnot(length(matches)<=1L)
new <- if(length(matches)) matches[[1L]] else req_perform(zreq("https://zenodo.org/api/deposit/depositions") |> req_method("POST") |> req_body_json(list(metadata=list(title=checkpoint_title,upload_type="dataset",description="Restricted W02 checkpoint and final recovery patches.",access_right="restricted",creators=list(list(name="ILRI Livestock Umbrella Review")))))) |> resp_body_json(simplifyVector=FALSE)
cat("Recovery draft ID:",new$id,"\n")
new <- req_perform(zreq(paste0("https://zenodo.org/api/deposit/depositions/",new$id))) |> resp_body_json(simplifyVector=FALSE)
bucket <- new$links$bucket
stopifnot(length(bucket)==1L,grepl("^https://zenodo\\.org/api/",bucket))
upload <- function(f,n=basename(f)) {
  req_perform(zreq(paste0(bucket,"/",n)) |> req_method("PUT") |> req_body_file(f))
  invisible(NULL)
}
done <- integer()
if(length(matches)){
  d <- req_perform(zreq(paste0("https://zenodo.org/api/deposit/depositions/",new$id))) |> resp_body_json(simplifyVector=FALSE)
  cf <- Filter(function(f) identical(f$filename %||% f$key,"checkpoint.rds"),d$files)
  if(length(cf)){
    p <- tempfile(); req_perform(zreq(cf[[1]]$links$download %||% cf[[1]]$links$content),path=p)
    state <- readRDS(p); unlink(p)
    stopifnot(identical(state$fingerprint,fingerprint),all(state$done %in% missing),!anyDuplicated(state$done),length(state$audit)==length(state$done))
    done <- state$done; patch <- state$patch; audit <- state$audit
    list2env(state$cache,cache)
    cat("Resumed",length(done),"entries\n")
  }
}
checkpoint <- function(){
  dir.create("outputs",showWarnings=FALSE)
  p <- tempfile(); on.exit(unlink(p))
  saveRDS(list(fingerprint=fingerprint,done=done,patch=patch,audit=audit,cache=as.list(cache)),p)
  stopifnot(file.copy(p,"outputs/checkpoint.rds",overwrite=TRUE))
  write_jsonl(patch,"outputs/abstract_patch.jsonl")
  write_jsonl(audit,"outputs/abstract_audit.jsonl")
  writeLines(toJSON(list(processed=length(done),total=length(missing),recovered=length(patch),draft_id=new$id,complete=setequal(done,missing)),auto_unbox=TRUE,pretty=TRUE),"outputs/progress.json")
  upload(p,"checkpoint.rds")
  cat("Checkpoint saved:",length(done),"of",length(missing),"entries; recovered:",length(patch),"\n")
}

for(i in setdiff(missing,done)){

  r<-rows[[i]]
  if(is.null(r$doi)||is.null(r$title)) {audit[[length(audit)+1L]]<-list(file=r$file,row=r$row,outcome="no_doi_or_title");done<-c(done,i);if(length(done)%%25L==0L)checkpoint();next}
  key<-digest(list(r$doi,norm_title(r$title)),algo="sha256")
  if(exists(key,cache,inherits=FALSE)) result<-get(key,cache) else {
    result<-list(abstract=NULL,provider=NULL,attempts=list())
    for(p in setdiff(providers,blocked)){
      h<-tryCatch(lookup(p,r),error=function(e)list(status=NA_integer_))
      st<-h$status %||% NA_integer_
      sim<-title_similarity(r$title,h$title)
      ok<-identical(r$doi,h$returned_doi)&&!is.na(sim)&&sim>=0.90&&!is.null(h$abstract)
      result$attempts[[p]]<-list(status=st,title_similarity=sim,matched=ok)
      if(!is.na(st)&&st %in% c(401L,403L,429L)) blocked<-union(blocked,p)
      if(ok){result$abstract<-h$abstract;result$provider<-p;break}
      Sys.sleep(0.2)
    }
    assign(key,result,cache)
  }
  audit[[length(audit)+1L]]<-list(file=r$file,row=r$row,outcome=if(is.null(result$abstract))"unresolved" else "recovered",attempts=result$attempts)
  if(!is.null(result$abstract))patch[[length(patch)+1L]]<-list(file=r$file,row=r$row,raw_sha256=r$raw_sha256,doi=r$doi,abstract=result$abstract,provider=result$provider)
  done<-c(done,i)
  if(length(done)%%25L==0L)checkpoint()
}
checkpoint()
stopifnot(setequal(done,missing),length(audit)==length(missing))
dir.create("outputs",showWarnings=FALSE)
write_jsonl(patch,"outputs/abstract_patch.jsonl");write_jsonl(audit,"outputs/abstract_audit.jsonl")
report<-list(source_doi="10.5281/zenodo.24831607",source_rows=length(rows),missing_before=length(missing),recovered=length(patch),missing_after=length(missing)-length(patch),providers=providers,blocked=blocked,unique_lookup_keys=length(ls(cache)),recovered_by_provider=as.list(table(vapply(patch,function(x)x$provider,character(1)))))
writeLines(toJSON(report,auto_unbox=TRUE,pretty=TRUE),"outputs/summary.json")
cat(toJSON(report,auto_unbox=TRUE,pretty=TRUE),"\n")
for(f in list.files("outputs",full.names=TRUE)) if(basename(f)!="checkpoint.rds") upload(f)
cat("Output draft ID:",new$id,"\n")
