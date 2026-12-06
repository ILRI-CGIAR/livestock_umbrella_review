library(jsonlite)
library(digest)
library(pdftools)
library(httr2)
dir.create("validation",showWarnings=FALSE)
schema <- fromJSON("prompts/w07_extraction_response_schema.json",simplifyVector=FALSE)
fields <- names(schema$properties$extraction$properties)
man <- read.csv("user_input/w07_pilot_pdf_manifest.csv",stringsAsFactors=FALSE)
stopifnot(nrow(man)==10L,length(fields)==18L)
zt <- Sys.getenv("ZENODO_ACCESS_TOKEN")
stopifnot(nzchar(zt))
norm <- function(x) trimws(gsub("[[:space:]]+"," ",gsub("\u00ad","",enc2utf8(x),fixed=TRUE)))
norm_obj <- function(x) trimws(gsub("[^[:alnum:]]+"," ",tolower(enc2utf8(x))))
dir.create("validation_pdfs",showWarnings=FALSE)
sha <- function(p) digest(p,algo="sha256",file=TRUE,serialize=FALSE)
zreq <- function(url) {
 stopifnot(grepl("^https://zenodo[.]org/api/",url))
 request(url) |> req_auth_bearer_token(zt) |> req_retry(max_tries=3) |> req_timeout(180)
}
# Use authenticated file endpoints, with the deposit listing as a fallback.
record <- tryCatch(resp_body_json(req_perform(zreq("https://zenodo.org/api/records/24890856")),simplifyVector=FALSE),error=function(e) NULL)
if(is.null(record) || !length(record$files)) record <- tryCatch(resp_body_json(req_perform(zreq("https://zenodo.org/api/deposit/depositions/24890856")),simplifyVector=FALSE),error=function(e) NULL)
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
pool <- file.path("validation_pdfs","pool")
dir.create(pool,showWarnings=FALSE)
candidates <- character()
for(j in seq_along(files)) {
 f <- files[[j]]
 url <- f$links$content
 if(is.null(url)) url <- f$links$download
 if(is.null(url)) url <- paste0("https://zenodo.org/api/records/24890856/files/",URLencode(file_names[j],reserved=TRUE),"/content")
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
hashes <- vapply(candidates,sha,character(1))
matches <- match(man$sha256,hashes)
write.csv(data.frame(pilot_id=man$pilot_id,checksum_matched=!is.na(matches)),"validation/deposit_match.csv",row.names=FALSE)
cat("Verified man hashes:",sum(!is.na(matches)),"of 10; deposit objects:",length(files),"\n")
stopifnot(all(!is.na(matches)))

paths <- candidates
rows <- list(); evidence <- list(); public <- list()
for(i in seq_len(nrow(man))){
 id <- man$pilot_id[i]
 obj <- fromJSON(file.path("prior_extraction",paste0(id,"_extraction.json")),simplifyVector=FALSE)
 pages <- pdf_text(paths[matches[i]])
 stopifnot(length(pages)==man$pages[i],setequal(names(obj$extraction),fields))
 page_norm <- vapply(pages,norm,character(1))
 coded <- vector("list",length(fields))
 objhash <- NA_character_
 for(j in seq_along(fields)){
  field <- fields[j]; x <- obj$extraction[[field]]
  vals <- as.character(unlist(x$value,use.names=FALSE))
  ev <- x$evidence
  codes <- vapply(ev,function(e)as.character(e$code),character(1))
  rows[[length(rows)+1L]] <- list(pilot_id=id,field=field,selected=length(vals),evidence_entries=length(ev),duplicate_evidence_codes=sum(duplicated(codes)),unlinked_codes=sum(!codes %in% vals),missing_evidence=sum(!vals[vals!="NR"] %in% codes))
  if(j==4L){
    # No verbatim objectives in public logs or unencrypted artifacts.
    objhash <- digest(norm_obj(paste(vals,collapse=" ")),algo="sha256",serialize=FALSE)
    coded[[j]] <- if(identical(vals,"NR")) "NR" else "REDACTED_OBJECTIVE"
  }else coded[[j]] <- if(is.character(x$value)) x$value else as.list(vals)
  for(k in seq_along(ev)){
   e <- ev[[k]]
   for(h in seq_along(e$locations)){
    loc <- e$locations[[h]]
    pg <- suppressWarnings(as.integer(loc$page))
    q <- norm(loc$quotation)
    doc_ok <- identical(loc$document,id)
    pg_ok <- length(pg)==1L&&!is.na(pg)&&pg>=1L&&pg<=length(pages)
    quote_ok <- nzchar(q)&&pg_ok&&grepl(q,page_norm[pg],fixed=TRUE)
    anywhere <- nzchar(q)&&any(vapply(page_norm,function(p)grepl(q,p,fixed=TRUE),logical(1)))
    evidence[[length(evidence)+1L]] <- list(pilot_id=id,field=field,evidence_index=k,location_index=h,document_matches=doc_ok,page_valid=pg_ok,quotation_on_page=quote_ok,quotation_any_page=anywhere)
   }
  }
 }
 public[[i]] <- list(pilot_id=id,codes=coded,objective_hash=objhash,supplementary_status=obj$supplementary_materials_status)
}
r <- do.call(rbind,lapply(rows,as.data.frame))
e <- do.call(rbind,lapply(evidence,as.data.frame))
write.csv(r,"validation/field_evidence_structure.csv",row.names=FALSE)
write.csv(e,"validation/evidence_location_checks.csv",row.names=FALSE)
write_json(list(fields=fields,records=public),"validation/coded_values_deidentified.json",auto_unbox=TRUE)
# De-identified categorical data only; no evidence quotations or original human data.
cat("W07_CODED_BEGIN\n")
for(p in public)cat(toJSON(p,auto_unbox=TRUE),"\n",sep="")
cat("W07_CODED_END\n")
cat("W07_EVIDENCE_SUMMARY ",toJSON(list(fields=nrow(r),selections=sum(r$selected),entries=sum(r$evidence_entries),duplicate_codes=sum(r$duplicate_evidence_codes),unlinked_codes=sum(r$unlinked_codes),missing_evidence=sum(r$missing_evidence),locations=nrow(e),doc_matches=sum(e$document_matches),valid_pages=sum(e$page_valid),quotes_on_page=sum(e$quotation_on_page),quotes_any_page=sum(e$quotation_any_page)),auto_unbox=TRUE),"\n",sep="")
cat("W07_EVIDENCE_BY_FIELD_BEGIN\n")
for(field in fields){
 a <- r[r$field==field,];b <- e[e$field==field,]
 cat(toJSON(list(field=field,missing_evidence=sum(a$missing_evidence),entries=sum(a$evidence_entries),locations=nrow(b),doc_matches=sum(b$document_matches),valid_pages=sum(b$page_valid),quotes_on_page=sum(b$quotation_on_page),quotes_any_page=sum(b$quotation_any_page)),auto_unbox=TRUE),"\n",sep="")
}
cat("W07_EVIDENCE_BY_FIELD_END\n")
