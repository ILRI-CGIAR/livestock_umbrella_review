library(httr2)
library(jsonlite)
library(digest)
id <- "24831607"
token <- Sys.getenv("ZENODO_ACCESS_TOKEN")
stopifnot(nzchar(token))
request_zenodo <- function(url) {
  stopifnot(grepl("^https://zenodo\\.org/api/", url))
  request(url) |> req_auth_bearer_token(token) |> req_retry(max_tries=3) |> req_timeout(180)
}
base <- paste0("https://zenodo.org/api/deposit/depositions/", id)
dep <- req_perform(request_zenodo(base)) |> resp_body_json(simplifyVector=FALSE)
files <- dep$files
if (is.null(files) || !length(files)) files <- req_perform(request_zenodo(paste0(base,"/files"))) |> resp_body_json(simplifyVector=FALSE)
names_f <- vapply(files,function(f) if(!is.null(f$filename)) f$filename else f$key,character(1))
expected <- c(paste0("batch_",2:8,"_4157.ris"),"batch_9_4161.ris","HAL 80% remaining_41 records.ris")
stopifnot(!anyDuplicated(names_f), all(expected %in% names_f))
parse_ris <- function(path) {
  x <- readLines(path, warn=FALSE, encoding="UTF-8")
  x <- sub("^\\ufeff","",x)
  starts <- grep("^TY  -",x)
  ends <- grep("^ER  -",x)
  stopifnot(length(starts)>0,length(starts)==length(ends),all(starts<ends),all(ends[-length(ends)]<starts[-1]))
  vapply(seq_along(starts),function(i){
    z <- x[starts[i]:ends[i]]
    tags <- grepl("^[A-Z0-9]{2}  -",z)
    tag <- cumsum(tags)
    vals <- vapply(which(grepl("^(AB|N2)  -",z)),function(j){
      a <- z[tag==tag[j]]
      a[1] <- sub("^[A-Z0-9]{2}  - *","",a[1])
      trimws(paste(a,collapse=" "))
    },character(1))
    any(nzchar(trimws(gsub("<[^>]*>|&nbsp;","",vals))))
  },logical(1))
}
out <- lapply(expected,function(n){
  f <- files[[match(n,names_f)]]
  url <- f$links$download
  if(is.null(url)) url <- f$links$content
  if(is.null(url)) stop("No download link for ",n)
  p <- tempfile(fileext=".ris")
  on.exit(unlink(p))
  req_perform(request_zenodo(url),path=p)
  a <- parse_ris(p)
  data.frame(file=n,records=length(a),with_abstract=sum(a),missing_abstract=sum(!a),sha256=digest(p,algo="sha256",file=TRUE,serialize=FALSE))
})
out <- do.call(rbind,out)
out$missing_pct <- round(100*out$missing_abstract/out$records,3)
print(out[,c("file","records","with_abstract","missing_abstract","missing_pct")],row.names=FALSE)
cat(sprintf("\nTOTAL records=%d with_abstract=%d missing_abstract=%d missing_pct=%.3f\n",sum(out$records),sum(out$with_abstract),sum(out$missing_abstract),100*sum(out$missing_abstract)/sum(out$records)))
dir.create("outputs",showWarnings=FALSE)
write.csv(out,"outputs/w04_abstract_audit.csv",row.names=FALSE)
