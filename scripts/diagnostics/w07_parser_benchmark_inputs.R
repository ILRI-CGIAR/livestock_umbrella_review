library(httr2)
library(jsonlite)
library(digest)
library(pdftools)
zt <- Sys.getenv("ZENODO_ACCESS_TOKEN")
stopifnot(nzchar(zt))
dir.create("w07_inputs",showWarnings=FALSE)
dir.create("w07_private",showWarnings=FALSE)
dir.create("w07_diagnostics",showWarnings=FALSE)
sha <- function(p) digest(p,algo="sha256",file=TRUE,serialize=FALSE)
dev <- read.csv("user_input/w07_pilot_pdf_manifest.csv",stringsAsFactors=FALSE)
stopifnot(nrow(dev)==10L)
zreq <- function(url) {
 stopifnot(grepl("^https://zenodo[.]org/api/",url))
 request(url) |> req_auth_bearer_token(zt) |> req_retry(max_tries=3) |> req_timeout(180)
}
# Use authenticated file endpoints, with the deposit listing as a fallback.
download_deposit <- function(deposit) {
record <- tryCatch(resp_body_json(req_perform(zreq(paste0("https://zenodo.org/api/records/",deposit))),simplifyVector=FALSE),error=function(e) NULL)
if(is.null(record) || !length(record$files)) record <- tryCatch(resp_body_json(req_perform(zreq(paste0("https://zenodo.org/api/deposit/depositions/",deposit))),simplifyVector=FALSE),error=function(e) NULL)
stopifnot(!is.null(record),length(record$files)>0)
files <- record$files
if(!is.null(files$entries)) files <- files$entries
name_of <- function(f) {
 if(!is.null(f$key)) return(f$key)
 if(!is.null(f$filename)) return(f$filename)
 ""
}
file_names <- vapply(files,name_of,character(1))
if(any(!nzchar(file_names))) {
 if(!is.null(names(files)) && all(nzchar(names(files)))) file_names <- names(files)
}
stopifnot(length(files)>0L,all(nzchar(file_names)))
# Match verified bytes, not filenames. Download only files listed by this deposit.
# Handle ZIP archives without exposing their contents or names in public logs.
pool <- file.path("w07_inputs",paste0("pool_",deposit))
dir.create(pool,showWarnings=FALSE)
candidates <- character()
for(j in seq_along(files)) {
 f <- files[[j]]
 url <- f$links$content
 if(is.null(url)) url <- f$links$download
 if(is.null(url)) url <- paste0("https://zenodo.org/api/records/",deposit,"/files/",URLencode(file_names[j],reserved=TRUE),"/content")
 dest <- file.path(pool,sprintf("deposit_%03d",j))
 ok <- tryCatch({req_perform(zreq(url),path=dest);TRUE},error=function(e) FALSE)
 if(!ok && !is.null(f$links$self)) ok <- tryCatch({req_perform(zreq(f$links$self),path=dest);TRUE},error=function(e) FALSE)
 if(!ok) stop("Deposit file download failed at index ",j,call.=FALSE)
 magic <- readBin(dest,"raw",n=5L)
 if(length(magic)>=4L && identical(magic[1:4],as.raw(c(80,75,3,4)))) {
   entries <- unzip(dest,list=TRUE)
   # Extract each entry into its own controlled filename via unz, not archive paths.
   for(k in seq_len(nrow(entries))) {
     if(entries$Length[k]==0) next
     target <- file.path(pool,sprintf("deposit_%03d_entry_%04d",j,k))
     con <- unz(dest,entries$Name[k],open="rb")
     out <- file(target,open="wb")
     repeat {
       buf <- readBin(con,"raw",n=65536L)
       if(!length(buf)) break
       writeBin(buf,out)
     }
     close(con);close(out)
     candidates <- c(candidates,target)
   }
 } else candidates <- c(candidates,dest)
}
# Only PDFs; neither filenames nor raw text are emitted publicly.
is_pdf <- vapply(candidates,function(p) identical(readBin(p,"raw",n=5L),charToRaw("%PDF-")),logical(1))
candidates <- candidates[is_pdf]
stopifnot(length(candidates)>0L)
candidates
}

files <- download_deposit("24890856")
matches <- match(dev$sha256,vapply(files,sha,character(1)))
stopifnot(!anyNA(matches),!anyDuplicated(matches))
for(i in seq_len(nrow(dev))) {
 dest <- file.path("w07_inputs",paste0(dev$pilot_id[i],".pdf"))
 stopifnot(file.copy(files[matches[i]],dest),identical(sha(dest),dev$sha256[i]),pdf_info(dest)$pages==dev$pages[i])
}
write.csv(dev[,c("pilot_id","doi","pages","sha256")],"w07_diagnostics/verified_manifest.csv",row.names=FALSE)
cat("Verified all ten original PDF hashes.\n")
