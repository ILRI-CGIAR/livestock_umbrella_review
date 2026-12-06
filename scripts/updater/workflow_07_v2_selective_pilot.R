library(httr2)
library(jsonlite)
library(digest)
library(pdftools)
dir.create("w07_private",showWarnings=FALSE)
dir.create("w07_diagnostics",showWarnings=FALSE)
dir.create("w07_inputs",showWarnings=FALSE)
stopifnot(Sys.getenv("GITHUB_RUN_ATTEMPT")=="1",nzchar(Sys.getenv("ZENODO_ACCESS_TOKEN")),nzchar(Sys.getenv("OPENAI_API_KEY")))
key <- Sys.getenv("OPENAI_API_KEY")
zt <- Sys.getenv("ZENODO_ACCESS_TOKEN")
dev <- read.csv("user_input/w07_pilot_pdf_manifest.csv",stringsAsFactors=FALSE)
val <- read.csv("user_input/w07_v2_validation_pdf_manifest.csv",stringsAsFactors=FALSE)
stopifnot(nrow(dev)==10L,nrow(val)==10L,!anyDuplicated(c(dev$pilot_id,val$pilot_id)),!anyDuplicated(tolower(c(dev$doi,val$doi))))
prompt_path <- "prompts/W07_extraction_prompt_V2_canonical.txt"
schema_path <- "prompts/w07_extraction_response_schema_v2_canonical.json"
prompt <- paste(readLines(prompt_path,warn=FALSE,encoding="UTF-8"),collapse="\n")
schema <- fromJSON(schema_path,simplifyVector=FALSE)
stopifnot(length(schema$properties$extraction$properties)==18L)
sha <- function(p) digest(p,algo="sha256",file=TRUE,serialize=FALSE)
input_rate_upper <- 0.125
output_rate <- 0.50
# Preflight-only until an explicit new expenditure ceiling is approved.
# An absent or zero authorised ceiling never enables paid inference.
ceiling <- as.numeric(Sys.getenv("W07_V2_APPROVED_BUDGET_USD","0"))
stopifnot(length(ceiling)==1L,is.finite(ceiling),ceiling>=0)
prior_spend <- 0
remaining <- ceiling
write_json(list(model="gpt-6-luna",deposits=c("24890856","24897823"),n=20L,arm="selective_images",approved_new_budget_usd=ceiling,pricing_basis="existing project conservative configured rates; all input tokens uncached",input_rate_upper_per_million=input_rate_upper,output_rate_per_million=output_rate,dpi=250L,image_detail="high",prompt_sha256=sha(prompt_path),schema_sha256=sha(schema_path)),"w07_diagnostics/config.json",auto_unbox=TRUE,pretty=TRUE)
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
dev_files <- download_deposit("24890856")
val_files <- download_deposit("24897823")
dev_hashes <- vapply(dev_files,sha,character(1))
dev_matches <- match(dev$sha256,dev_hashes)
stopifnot(all(!is.na(dev_matches)),!anyDuplicated(dev_matches))
# Verify validation identities using DOI or a near-exact title on the first two pages.
# Do not match a DOI appearing in a bibliography later in the PDF.
compact <- function(x) gsub("[^[:alnum:]]","",tolower(enc2utf8(x)))
first_pages <- lapply(val_files,function(p)tryCatch(paste(head(pdf_text(p),2L),collapse=" "),error=function(e)""))
val_matches <- integer(nrow(val))
val_method <- character(nrow(val))
for(i in seq_len(nrow(val))) {
 doi <- tolower(val$doi[i])
 title <- compact(val$title[i])
 title_hits <- vapply(first_pages,function(t)grepl(title,compact(t),fixed=TRUE),logical(1))
 doi_hits <- vapply(first_pages,function(t)grepl(doi,gsub("[[:space:]]+","",tolower(t)),fixed=TRUE),logical(1))
 hits <- which(title_hits)
 if(length(hits)==0L) hits <- which(doi_hits)
 if(length(hits)>1L) hits <- hits[doi_hits[hits]]
 if(length(hits)!=1L) stop("Validation PDF identity unresolved or ambiguous: ",val$pilot_id[i],call.=FALSE)
 val_matches[i] <- hits
 val_method[i] <- if(title_hits[hits]&&doi_hits[hits]) "title_and_doi" else if(title_hits[hits]) "title" else "doi"
}
stopifnot(!anyDuplicated(val_matches))
paths <- c(dev_files[dev_matches],val_files[val_matches])
manifest <- rbind(data.frame(pilot_id=dev$pilot_id,doi=dev$doi,sample_set="development",deposit="24890856",sha256=dev$sha256,pages=dev$pages,identity="sha256"),data.frame(pilot_id=val$pilot_id,doi=val$doi,sample_set="validation",deposit="24897823",sha256=vapply(val_files[val_matches],sha,character(1)),pages=vapply(val_files[val_matches],function(p)pdf_info(p)$pages,integer(1)),identity=val_method))
stopifnot(nrow(manifest)==20L,!anyDuplicated(manifest$sha256),!anyDuplicated(manifest$pilot_id))
write.csv(manifest,"w07_diagnostics/verified_pdf_manifest.csv",row.names=FALSE)
cat("Verified 10 original PDF hashes and 10 independent validation identities; no overlaps.\n")

api <- function(path) request(paste0("https://api.openai.com",path)) |> req_auth_bearer_token(key) |> req_timeout(600) |> req_error(is_error=function(resp)FALSE)
count_input <- function(body,id,arm) {
 resp <- tryCatch(req_perform(api("/v1/responses/input_tokens") |> req_body_json(body[c("model","input","reasoning","text")],auto_unbox=TRUE)),error=function(e)NULL)
 if(is.null(resp)) stop("Input token preflight transport failure: ",id," ",arm,call.=FALSE)
 if(resp_status(resp)!=200L) {
   er <- tryCatch(resp_body_json(resp,simplifyVector=FALSE),error=function(e)NULL)
   write_json(er,file.path("w07_private",paste0(id,"_",arm,"_preflight_error.json")),auto_unbox=TRUE,pretty=TRUE)
   # Report only safe diagnostic identifiers; never log request contents or source text.
   code <- if(is.null(er$error$code)) "" else as.character(er$error$code)
   param <- if(is.null(er$error$param)) "" else as.character(er$error$param)
   msg <- if(is.null(er$error$message)) "" else as.character(er$error$message)
   diagnostic <- if(grepl("does not support|not supported|unsupported",msg,ignore.case=TRUE)) "unsupported capability or parameter" else if(grepl("base64|decode|invalid image|image format",msg,ignore.case=TRUE)) "image encoding or format" else if(grepl("too large|maximum|limit",msg,ignore.case=TRUE)) "request size or limit" else "other"
   safe <- function(x) if(length(x)==1L && grepl("^[a-zA-Z0-9_.\\[\\]-]{1,100}$",x)) x else "redacted"
   cat("Preflight diagnostic:",diagnostic,"; code:",safe(code),"; param:",safe(param),"\n")
   # Some endpoint implementations reject high detail on the token-count route.
   # Try the identical payload with automatic detail; retain the actual counted
   # payload for inference only if the entire paired preflight succeeds.
   if(arm!="text_preflight" && grepl("detail",paste(param,msg),ignore.case=TRUE)){
     stop("Image detail parameter rejected; inspect diagnostic before changing representation",call.=FALSE)
   }
   stop("Input token preflight rejected: ",id," ",arm," HTTP ",resp_status(resp),call.=FALSE)
 }
 ct <- tryCatch(resp_body_json(resp,simplifyVector=TRUE)$input_tokens,error=function(e)NULL)
 stopifnot(length(ct)==1L,is.finite(ct),ct>0)
 as.numeric(ct)
}
make_body <- function(contents,maxout=16000L) list(model="gpt-6-luna",store=FALSE,reasoning=list(effort="low"),input=list(list(role="system",content=list(list(type="input_text",text=prompt))),list(role="user",content=contents)),text=list(verbosity="low",format=list(type="json_schema",name="livestock_w07_extraction",strict=TRUE,schema=schema)),max_output_tokens=maxout)
# Inspect raster image metadata without rendering or OCRing page content.
# Captions and low text volume also flag likely vector figures or graphical pages.
select_pages <- function(dest,pages) {
 n <- length(pages)
 lines <- suppressWarnings(system2("pdfimages",c("-list",shQuote(dest)),stdout=TRUE,stderr=TRUE))
 stopifnot(is.null(attr(lines,"status")) || attr(lines,"status")==0L)
 raster <- rep(FALSE,n)
 for(line in lines) {
   tok <- strsplit(trimws(line),"[[:space:]]+")[[1]]
   if(length(tok)<5L || !grepl("^[0-9]+$",tok[1]) || tok[3]!="image") next
   pg <- suppressWarnings(as.integer(tok[1])); w <- suppressWarnings(as.numeric(tok[4])); h <- suppressWarnings(as.numeric(tok[5]))
   if(!anyNA(c(pg,w,h)) && pg>=1L && pg<=n && min(w,h)>=100 && w*h>=40000) raster[pg] <- TRUE
 }
 captions <- vapply(pages,function(p)grepl("(?im)^\\s*(?:fig(?:ure)?\\.?|table|plate|map)\\s*\\.?\\s*[A-Z]?[0-9]+(?:[a-z])?\\s*(?:[.:|]|\\s{2,})",p,perl=TRUE),logical(1))
 chars <- nchar(gsub("[[:space:]]+","",pages))
 low <- chars<500L
 data.frame(page=seq_len(n),raster=raster,caption=captions,low_text=low,nonspace_chars=chars,selected=raster|captions|low)
}
bodies <- list()
pre <- data.frame()
page_audit <- data.frame()
for(i in seq_len(nrow(manifest))) {
 id <- manifest$pilot_id[i]
 dest <- file.path("w07_inputs",paste0(id,".pdf"))
 stopifnot(file.copy(paths[i],dest,overwrite=FALSE),identical(sha(dest),manifest$sha256[i]))
 pages <- pdf_text(dest)
 stopifnot(length(pages)==manifest$pages[i],length(pages)>0L)
 selection <- select_pages(dest,pages)
 selection$pilot_id <- id
 # Same render for both arms; the selected arm is a literal subset of all pages.
 if(id=="PILOT04") stopifnot(selection$selected[5L])
 image_dir <- file.path("w07_inputs",id)
 dir.create(image_dir,showWarnings=FALSE)
 img_paths <- file.path(image_dir,sprintf("page_%03d.jpg",seq_along(pages)))
 pdftools::pdf_convert(dest,format="jpeg",pages=seq_along(pages),filenames=img_paths,dpi=250,verbose=FALSE)
 stopifnot(all(file.exists(img_paths)),all(file.size(img_paths)>0))
 selection$jpeg_bytes <- file.size(img_paths)
 page_audit <- rbind(page_audit,selection)
 write.csv(page_audit,"w07_diagnostics/page_selection.csv",row.names=FALSE)
 doc <- paste0("DOCUMENT ID: ",id,"\nDOI: ",manifest$doi[i],"\n",paste(sprintf("=== PHYSICAL PDF PAGE %d ===\n%s",seq_along(pages),pages),collapse="\n\n"))
 plain <- list(list(type="input_text",text=doc))
 baseline_count <- count_input(make_body(plain),id,"text_preflight")
 image_parts <- lapply(seq_along(pages),function(pg){
   bytes <- readBin(img_paths[pg],"raw",n=file.size(img_paths[pg]))
   list(list(type="input_text",text=sprintf("DOCUMENT ID: %s — rendered image of PHYSICAL PDF PAGE %d",id,pg)),
        list(type="input_image",image_url=paste0("data:image/jpeg;base64,",gsub("[[:space:]]+","",jsonlite::base64_enc(bytes))),detail="high"))
 })
 for(arm in "selective_images"){
   selected <- which(selection$selected)
   contents <- c(plain,unlist(image_parts[selected],recursive=FALSE))
   stopifnot(length(contents)==1L+2L*length(selected),all(vapply(contents,function(x)is.list(x)&&length(x$type)==1L,logical(1))))
   body <- make_body(contents)
   payload_bytes <- nchar(toJSON(body,auto_unbox=TRUE),type="bytes")
   if(payload_bytes>45000000)stop("Request exceeds conservative payload size limit: ",id," ",arm,call.=FALSE)
   ct <- count_input(body,id,arm)
   if(length(selected)>0 && ct<=baseline_count) stop("Provider token counter did not account for images: ",id," ",arm,call.=FALSE)
   tag <- paste(arm,id,sep="_")
   bodies[[tag]] <- body
   pre <- rbind(pre,data.frame(tag=tag,arm=arm,pilot_id=id,sample_set=manifest$sample_set[i],pages=length(pages),images=length(selected),image_pages=paste(selected,collapse=";"),text_only_input_tokens=baseline_count,input_tokens=ct,image_increment_tokens=ct-baseline_count,payload_bytes=payload_bytes))
   write.csv(pre,"w07_diagnostics/preflight.csv",row.names=FALSE)
   cat("Preflight",id,arm,":",length(selected),"images;",ct,"input tokens\n")
 }
}
stopifnot(nrow(pre)==20L,all(table(pre$sample_set)==10L),all(pre$arm=="selective_images"))
# Use the previous successful multimodal output cap for direct comparability.
maxout <- 12149L
pre$max_output_tokens <- maxout
pre$max_cost_usd <- ((pre$input_tokens+1024)*input_rate_upper+maxout*output_rate)/1e6
reserve <- sum(pre$max_cost_usd)
write.csv(pre,"w07_diagnostics/preflight.csv",row.names=FALSE)
budget <- list(requests=20L,output_cap=maxout,estimated_max_cost_usd=reserve,approved_new_budget_usd=ceiling,cost_by_set=as.list(tapply(pre$max_cost_usd,pre$sample_set,sum)),images_by_set=as.list(tapply(pre$images,pre$sample_set,sum)),input_tokens_by_set=as.list(tapply(pre$input_tokens,pre$sample_set,sum)),decision=if(ceiling>=reserve&&ceiling>0)"approved" else "preflight_only_no_paid_calls")
write_json(budget,"w07_diagnostics/budget_preflight.json",auto_unbox=TRUE,pretty=TRUE)
cat("W07_V2_PREFLIGHT ",toJSON(budget,auto_unbox=TRUE),"\n",sep="")
if(ceiling<=0||reserve>ceiling) {
 cat("Preflight complete; no paid extraction requests submitted.\n")
 quit(save="no",status=0L)
}
stopifnot(is.finite(reserve),reserve<=ceiling+1e-9)
validate_links <- function(parsed,id,npage) {
 issues <- character()
 add <- function(x) issues <<- c(issues,x)
 check_loc <- function(locs) {
   if(!length(locs)) return(FALSE)
   all(vapply(locs,function(l) {
     pg <- suppressWarnings(as.integer(l$page))
     identical(l$document,id)&&length(pg)==1L&&!is.na(pg)&&pg>=1L&&pg<=npage&&is.character(l$quotation)&&length(l$quotation)==1L&&nzchar(trimws(l$quotation))
   },logical(1)))
 }
 fallback <- c("Unclear/ not reported/ not relevant","Not explicitly stated/ not relevant","Not explicitly stated/data not separated/not relevant","LMIC context but regions/countries not explicitly stated")
 for(field in names(parsed$extraction)){
   x <- parsed$extraction[[field]]
   v <- as.character(unlist(x$value,use.names=FALSE))
   codes <- vapply(x$evidence,function(e)e$code,character(1))
   if(anyDuplicated(v)||anyDuplicated(codes)||any(!codes %in% v))add("duplicate_or_unlinked_category")
   if(any(!setdiff(v,c("NR",fallback))%in%codes))add("missing_category_evidence")
   if(length(x$evidence)&&!all(vapply(x$evidence,function(e)check_loc(e$locations),logical(1))))add("invalid_category_location")
 }
 a <- parsed$extraction[["LIVESTOCK ANIMALS"]]
 vals <- as.character(unlist(a$value,use.names=FALSE))
 sp <- a$species_evidence
 names_sp <- vapply(sp,function(e)tolower(trimws(e$species)),character(1))
 codes_sp <- vapply(sp,function(e)e$code,character(1))
 others <- tolower(trimws(as.character(unlist(a$other_specification,use.names=FALSE))))
 if(any(!nzchar(names_sp))||anyDuplicated(names_sp)||any(!codes_sp%in%vals))add("invalid_species_link")
 if(!setequal(others,names_sp[codes_sp=="Other"]))add("other_species_mismatch")
 if("Other"%in%vals&&!length(others))add("other_species_missing")
 if(length(sp)&&!all(vapply(sp,function(e)check_loc(e$locations),logical(1))))add("invalid_species_location")
 # Cannot establish semantic completeness by schema checks alone.
 unique(issues)
}

# One inference POST per article per arm, no paid retries, no reference labels.
ledger <- pre[,c("tag","arm","pilot_id","sample_set","images")]
ledger$status <- "not_submitted"
ledger$link_validation <- "not_assessed"
ledger$input_tokens <- NA_real_
ledger$cached_tokens <- NA_real_
ledger$output_tokens <- NA_real_
ledger$cost_upper_usd <- 0
for(i in seq_len(nrow(pre))){
 tag <- pre$tag[i]
 body <- bodies[[tag]]
 body$max_output_tokens <- maxout
 stopifnot(prior_spend+sum(ledger$cost_upper_usd)+sum(pre$max_cost_usd[ledger$status=="not_submitted"])<=ceiling+1e-9)
 ledger$status[i] <- "submitted"
 ledger$cost_upper_usd[i] <- pre$max_cost_usd[i]
 write.csv(ledger,"w07_diagnostics/cost_ledger.csv",row.names=FALSE)
 response <- tryCatch(req_perform(api("/v1/responses") |> req_body_json(body,auto_unbox=TRUE)),error=function(e)NULL)
 if(is.null(response)){
   ledger$status[i] <- "transport_failure_reserved"
 }else{
   raw <- resp_body_string(response)
   writeLines(raw,file.path("w07_private",paste0(tag,"_raw.json")),useBytes=TRUE)
   b <- tryCatch(fromJSON(raw,simplifyVector=FALSE),error=function(e)NULL)
   u <- b$usage
   if(!is.null(u$input_tokens)&&!is.null(u$output_tokens)){
     cached <- if(is.null(u$input_tokens_details$cached_tokens)) 0 else u$input_tokens_details$cached_tokens
     ledger$input_tokens[i] <- u$input_tokens
     ledger$cached_tokens[i] <- cached
     ledger$output_tokens[i] <- u$output_tokens
     # No speculative cache discount: conservative gross cost.
     ledger$cost_upper_usd[i] <- (u$input_tokens*input_rate_upper+u$output_tokens*output_rate)/1e6
   }
   ledger$status[i] <- "response_failure"
   if(resp_status(response)==200L && identical(b$status,"completed") && is.character(b$model) && startsWith(b$model,"gpt-6-luna")){
     out <- unlist(lapply(b$output,function(o)if(identical(o$type,"message"))lapply(o$content,function(c)if(identical(c$type,"output_text"))c$text else NULL)else NULL),use.names=FALSE)
     parsed <- tryCatch(fromJSON(paste(out,collapse=""),simplifyVector=FALSE),error=function(e)NULL)
     if(!is.null(parsed)&&setequal(names(parsed$extraction),names(schema$properties$extraction$properties))){
       write_json(parsed,file.path("w07_private",paste0(tag,"_extraction.json")),auto_unbox=TRUE,pretty=TRUE)
       issues <- validate_links(parsed,pre$pilot_id[i],pre$pages[i])
       ledger$link_validation[i] <- if(length(issues))paste(issues,collapse=";") else "pass"
       ledger$status[i] <- "completed"
     }else ledger$status[i] <- "invalid_extraction"
   }
 }
 write.csv(ledger,"w07_diagnostics/cost_ledger.csv",row.names=FALSE)
 cat(tag,ledger$status[i],"; cumulative combined cost upper USD",prior_spend+sum(ledger$cost_upper_usd),"\n")
 stopifnot(prior_spend+sum(ledger$cost_upper_usd)+sum(pre$max_cost_usd[ledger$status=="not_submitted"])<=ceiling+1e-9)
}
summary <- list(completed=sum(ledger$status=="completed"),submitted=sum(ledger$status!="not_submitted"),completed_by_set=as.list(tapply(ledger$status=="completed",ledger$sample_set,sum)),images_by_set=as.list(tapply(ledger$images,ledger$sample_set,sum)),cost_upper_by_set=as.list(tapply(ledger$cost_upper_usd,ledger$sample_set,sum)),additional_cost_upper_usd=sum(ledger$cost_upper_usd),combined_cost_upper_usd=prior_spend+sum(ledger$cost_upper_usd))
write_json(summary,"w07_diagnostics/summary.json",auto_unbox=TRUE,pretty=TRUE)
cat("W07_V2_SUMMARY ",toJSON(summary,auto_unbox=TRUE),"\n",sep="")
stopifnot(all(ledger$status=="completed"))
