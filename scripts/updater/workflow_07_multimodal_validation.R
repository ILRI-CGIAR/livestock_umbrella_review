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

# Normalisation is deliberately separate from the original exact-match diagnostic.
# NFKC resolves ligatures and compatibility glyphs; line-break hyphens and
# discretionary soft hyphens are removed. Punctuation, case and spacing are
# ignored in the compact representation, but digits and letters are retained.
normalise_unicode <- function(x) {
 x <- stringi::stri_trans_nfkc(enc2utf8(x))
 x <- gsub("\u00ad","",x,fixed=TRUE)
 x <- gsub("[[:alpha:]]\\K[-\u2010\u2011][ \t]*\\r?\\n[ \t]*(?=[[:alpha:]])","",x,perl=TRUE)
 x <- stringi::stri_trans_tolower(x)
 x <- stringi::stri_replace_all_regex(x,"[\\p{Z}\\s]+"," ")
 trimws(x)
}
compact <- function(x) stringi::stri_replace_all_regex(normalise_unicode(x),"[^\\p{L}\\p{N}]","")
spaced <- function(x) trimws(stringi::stri_replace_all_regex(normalise_unicode(x),"[^\\p{L}\\p{N}]+"," "))
# Partial Levenshtein measures distance to the best contiguous source substring,
# rather than penalising the quotation for being shorter than its source page.
# An ordered segment check additionally handles explicitly marked omissions.
partial_score <- function(q,p) {
 if(!nzchar(q)||!nzchar(p)) return(0)
 if(grepl(q,p,fixed=TRUE)) return(1)
 d <- as.numeric(adist(q,p,partial=TRUE,fixed=TRUE,ignore.case=FALSE))
 max(0,1-d/nchar(q,type="chars"))
}
ordered_segments <- function(q,p) {
 parts <- strsplit(q,"(?:\\.{3,}|\u2026)",perl=TRUE)[[1]]
 parts <- vapply(parts,compact,character(1))
 parts <- parts[nzchar(parts)]
 if(length(parts)<2L || any(nchar(parts)<4L)) return(FALSE)
 pos <- 1L
 for(part in parts){
   m <- regexpr(part,substring(p,pos),fixed=TRUE)[1]
   if(m<1L) return(FALSE)
   pos <- pos+m-1L+nchar(part)
 }
 TRUE
}
# Sanity checks make the metric fail closed if the runner's implementation
# does not support the intended partial-distance behaviour.
stopifnot(compact("A \ufb01ne inter-\nnational test.")=="afineinternationaltest",
          partial_score("livestock","a livestock review")==1,
          abs(partial_score("livestok","a livestock review")-0.875)<1e-8,
          ordered_segments("alpha ... gamma","alphabetagamma"))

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
for(arm in c("selective_images","all_page_images")) {
 dir.create(file.path("validation",arm),showWarnings=FALSE)
 cat("W07_ARM_BEGIN ",arm,"\n",sep="")
rows <- list(); evidence <- list(); public <- list()
for(i in seq_len(nrow(man))){
 id <- man$pilot_id[i]
 obj <- fromJSON(file.path("prior_extraction",paste0(arm,"_",id,"_extraction.json")),simplifyVector=FALSE)
 pages <- pdf_text(paths[matches[i]])
 stopifnot(length(pages)==man$pages[i],setequal(names(obj$extraction),fields))
 page_norm <- vapply(pages,norm,character(1))
 page_compact <- vapply(pages,compact,character(1))
 page_spaced <- vapply(pages,spaced,character(1))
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
    qc <- compact(loc$quotation)
    qs <- spaced(loc$quotation)
    exact_compact <- nzchar(qc) && pg_ok && grepl(qc,page_compact[pg],fixed=TRUE)
    seg <- vapply(page_compact,function(p) ordered_segments(loc$quotation,p),logical(1))
    # Score each page independently to preserve the original physical-page reference.
    sc <- vapply(page_compact,function(p) partial_score(qc,p),numeric(1))
    ss <- vapply(page_spaced,function(p) partial_score(qs,p),numeric(1))
    sc[seg] <- 1
    cited <- if(pg_ok) sc[pg] else NA_real_
    cited_spaced <- if(pg_ok) ss[pg] else NA_real_
    best <- max(sc)
    best_pg <- if(pg_ok && sc[pg]==best) pg else which.max(sc)
    cls <- if(!pg_ok) "invalid_page" else if(quote_ok) "whitespace_exact" else if(exact_compact) "normalised_exact" else if(seg[pg]) "ordered_ellipsis_segments" else if(cited>=0.90) "similarity_90_plus" else if(cited>=0.80) "similarity_80_to_90" else "below_80"
    evidence[[length(evidence)+1L]] <- list(pilot_id=id,field=field,evidence_index=k,location_index=h,document_matches=doc_ok,page_valid=pg_ok,quotation_on_page=quote_ok,quotation_any_page=anywhere,normalised_exact_on_page=exact_compact,ordered_segments_on_page=pg_ok&&seg[pg],quotation_alnum_chars=nchar(qc),short_quotation=nchar(qc)<20L,similarity_cited_page=cited,similarity_spaced_cited_page=cited_spaced,similarity_best_page=best,best_page=best_pg,similarity_spaced_best_page=max(ss),match_class=cls)
   }
  }
 }
 public[[i]] <- list(pilot_id=id,codes=coded,objective_hash=objhash,supplementary_status=obj$supplementary_materials_status)
}
r <- do.call(rbind,lapply(rows,as.data.frame))
e <- do.call(rbind,lapply(evidence,as.data.frame))
write.csv(r,file.path("validation",arm,"field_evidence_structure.csv"),row.names=FALSE)
write.csv(e,file.path("validation",arm,"evidence_location_checks.csv"),row.names=FALSE)
write_json(list(fields=fields,records=public),file.path("validation",arm,"coded_values_deidentified.json"),auto_unbox=TRUE)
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

summarise_similarity <- function(b) {
 n <- nrow(b)
 if(!n) return(list(locations=0L))
 x <- b$similarity_cited_page
 y <- b$similarity_best_page
 list(locations=n,whitespace_exact=sum(b$quotation_on_page),normalised_exact=sum(b$normalised_exact_on_page),ellipsis_segments=sum(b$ordered_segments_on_page),short_quotations=sum(b$short_quotation),mean_cited=mean(x,na.rm=TRUE),median_cited=median(x,na.rm=TRUE),mean_spaced_cited=mean(b$similarity_spaced_cited_page,na.rm=TRUE),mean_best=mean(y),median_best=median(y),cited_95=sum(x>=0.95,na.rm=TRUE),cited_90=sum(x>=0.90,na.rm=TRUE),cited_80=sum(x>=0.80,na.rm=TRUE),best_95=sum(y>=0.95),best_90=sum(y>=0.90),best_80=sum(y>=0.80),better_elsewhere=sum(y>x+0.05,na.rm=TRUE),below_80_anywhere=sum(y<0.80),class_counts=as.list(table(b$match_class)))
}
overall <- summarise_similarity(e)
write_json(overall,file.path("validation",arm,"similarity_summary.json"),auto_unbox=TRUE,pretty=TRUE)
cat("W07_SIMILARITY_SUMMARY ",toJSON(overall,auto_unbox=TRUE),"\n",sep="")
cat("W07_SIMILARITY_BY_FIELD_BEGIN\n")
for(field in fields)cat(toJSON(c(list(field=field),summarise_similarity(e[e$field==field,])),auto_unbox=TRUE),"\n",sep="")
cat("W07_SIMILARITY_BY_FIELD_END\n")

cat("W07_ARM_END ",arm,"\n",sep="")
}
