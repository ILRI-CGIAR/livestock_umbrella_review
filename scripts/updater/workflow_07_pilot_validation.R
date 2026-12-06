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
zreq <- function(url) {stopifnot(grepl("^https://zenodo[.]org/api/",url));request(url)|>req_auth_bearer_token(zt)|>req_retry(max_tries=3)|>req_timeout(180)}
rec <- resp_body_json(req_perform(zreq("https://zenodo.org/api/records/24890856")),simplifyVector=FALSE)
files <- rec$files
if(!is.null(files$entries)) files <- files$entries
stopifnot(length(files)==10L)
dir.create("validation_pdfs",showWarnings=FALSE)
paths <- character(length(files))
for(i in seq_along(files)){
 f <- files[[i]]
 nm <- if(!is.null(f$key)) f$key else if(!is.null(f$filename)) f$filename else names(files)[i]
 url <- if(!is.null(f$links$content)) f$links$content else if(!is.null(f$links$download)) f$links$download else paste0("https://zenodo.org/api/records/24890856/files/",URLencode(nm,reserved=TRUE),"/content")
 paths[i] <- file.path("validation_pdfs",sprintf("%02d.pdf",i))
 ok <- tryCatch({req_perform(zreq(url),path=paths[i]);TRUE},error=function(e) FALSE)
 if(!ok && !is.null(f$links$self)) ok <- tryCatch({req_perform(zreq(f$links$self),path=paths[i]);TRUE},error=function(e) FALSE)
 stopifnot(ok)
}
hashes <- vapply(paths,function(p)digest(p,algo="sha256",file=TRUE,serialize=FALSE),character(1))
matches <- match(man$sha256,hashes)
stopifnot(all(!is.na(matches)))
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
