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
# Recover by immutable bytes from the successful opposite-prompt arm.
dev <- read.csv("historical/verified_manifest.csv",stringsAsFactors=FALSE)
stopifnot(nrow(dev)==10L,!anyDuplicated(dev$pilot_id),!anyDuplicated(tolower(dev$doi)),!anyDuplicated(dev$sha256),all(grepl("^[0-9a-f]{64}$",dev$sha256)))
deposit <- Sys.getenv("W07_SAMPLE_DEPOSIT")
stopifnot(deposit %in% c("24897823","25149181"))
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
pool <- tempfile(paste0("pool_",deposit,"_"),tmpdir="w07_inputs")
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
 if(!ok) { cat("Candidate download failed at index",j,"; will retry missing hashes if necessary.\n"); next }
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
candidates
}

# Do not require the deposit to contain exactly ten files: ignore duplicates,
# additional files and incomplete responses. Match only the frozen SHA-256 values.
found <- setNames(rep(NA_character_,nrow(dev)),dev$sha256)
for(attempt in seq_len(3L)){
  candidates <- tryCatch(download_deposit(deposit),error=function(e) { cat("Deposit retrieval attempt",attempt,"failed.\n"); character() })
  if(length(candidates)){
    hashes <- vapply(candidates,sha,character(1))
    for(h in intersect(names(found)[is.na(found)],hashes))found[h] <- candidates[match(h,hashes)]
  }
  cat("Recovery attempt",attempt,":",sum(!is.na(found)),"of",nrow(dev),"expected PDF hashes recovered; candidate PDFs:",length(candidates),"\n")
  if(all(!is.na(found)))break
  if(attempt<3L)Sys.sleep(10*attempt)
}
stopifnot(all(!is.na(found)))
for(i in seq_len(nrow(dev))){
  dest <- file.path("w07_inputs",paste0(dev$pilot_id[i],".pdf"))
  stopifnot(file.copy(found[[dev$sha256[i]]],dest,overwrite=TRUE),identical(sha(dest),dev$sha256[i]),pdf_info(dest)$pages==dev$pages[i])
}
write.csv(dev[,c("pilot_id","doi","pages","sha256")],"w07_diagnostics/verified_manifest.csv",row.names=FALSE)
cat("Verified all ten original PDF hashes and page counts against successful opposite-prompt arm.\n")
