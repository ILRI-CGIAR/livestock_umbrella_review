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
manifest <- read.csv("user_input/w07_pilot_pdf_manifest.csv",stringsAsFactors=FALSE)
stopifnot(nrow(manifest)==10L,!anyDuplicated(manifest$pilot_id),!anyDuplicated(manifest$filename))
prompt <- paste(readLines("prompts/W07_extraction_prompt_V1_rev4.txt",warn=FALSE,encoding="UTF-8"),collapse="\n")
schema <- fromJSON("prompts/w07_extraction_response_schema.json",simplifyVector=FALSE)
stopifnot(length(schema$properties$extraction$properties)==18L)
sha <- function(p) digest(p,algo="sha256",file=TRUE,serialize=FALSE)
prior <- read.csv("prior_archive/cost_ledger.csv",stringsAsFactors=FALSE)
stopifnot(nrow(prior)==10L,setequal(prior$pilot_id,manifest$pilot_id),all(prior$status=="completed"),all(is.finite(prior$cost_upper_usd)),all(prior$cost_upper_usd>=0))
prior_spend <- sum(prior$cost_upper_usd)
ceiling <- 0.30
remaining <- ceiling-prior_spend
stopifnot(remaining>0)
input_rate_upper <- 0.125
output_rate <- 0.50
# Use the existing conservative screening rate for all input tokens; do not
# assume cache discounts or a cheaper image rate.
write_json(list(model="gpt-6-luna",deposit="24890856",n=10L,arms=c("selective_images","all_page_images"),budget_usd=ceiling,prior_spend_usd=prior_spend,remaining_usd=remaining,input_rate_upper_per_million=input_rate_upper,output_rate_per_million=output_rate,pricing_basis="existing project rate configuration; image input counted by provider",dpi=250L,image_detail="high",prompt_sha256=sha("prompts/W07_extraction_prompt_V1_rev4.txt"),schema_sha256=sha("prompts/w07_extraction_response_schema.json")), "w07_diagnostics/config.json",auto_unbox=TRUE,pretty=TRUE)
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
pool <- file.path("w07_inputs","pool")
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
matches <- match(manifest$sha256,hashes)
write.csv(data.frame(pilot_id=manifest$pilot_id,checksum_matched=!is.na(matches)),"w07_diagnostics/deposit_match.csv",row.names=FALSE)
cat("Verified manifest hashes:",sum(!is.na(matches)),"of 10; deposit objects:",length(files),"\n")
stopifnot(all(!is.na(matches)))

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
for(i in seq_len(10)) {
 id <- manifest$pilot_id[i]
 dest <- file.path("w07_inputs",paste0(id,".pdf"))
 stopifnot(file.copy(candidates[matches[i]],dest,overwrite=FALSE),identical(sha(dest),manifest$sha256[i]))
 pages <- pdf_text(dest)
 stopifnot(length(pages)==manifest$pages[i],all(nchar(trimws(pages))>0))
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
 for(arm in c("selective_images","all_page_images")){
   selected <- if(arm=="selective_images") which(selection$selected) else seq_along(pages)
   contents <- c(plain,unlist(image_parts[selected],recursive=FALSE))
   stopifnot(length(contents)==1L+2L*length(selected),all(vapply(contents,function(x)is.list(x)&&length(x$type)==1L,logical(1))))
   body <- make_body(contents)
   payload_bytes <- nchar(toJSON(body,auto_unbox=TRUE),type="bytes")
   if(payload_bytes>45000000)stop("Request exceeds conservative payload size limit: ",id," ",arm,call.=FALSE)
   ct <- count_input(body,id,arm)
   if(length(selected)>0 && ct<=baseline_count) stop("Provider token counter did not account for images: ",id," ",arm,call.=FALSE)
   tag <- paste(arm,id,sep="_")
   bodies[[tag]] <- body
   pre <- rbind(pre,data.frame(tag=tag,arm=arm,pilot_id=id,pages=length(pages),images=length(selected),image_pages=paste(selected,collapse=";"),text_only_input_tokens=baseline_count,input_tokens=ct,image_increment_tokens=ct-baseline_count,payload_bytes=payload_bytes))
   write.csv(pre,"w07_diagnostics/preflight.csv",row.names=FALSE)
   cat("Preflight",id,arm,":",length(selected),"images;",ct,"input tokens\n")
 }
}
stopifnot(nrow(pre)==20L,all(table(pre$arm)==10L),sum(pre$images[pre$arm=="all_page_images"])==sum(manifest$pages))
# Reserve both arms in full, at the worst-case uncached rate and with a
# per-request 1024-token safety margin. Retain the original output limit
# wherever possible; if required use one common, still generous limit.
input_reserve <- sum(pre$input_tokens+1024)*input_rate_upper/1e6
affordable <- floor((remaining-input_reserve)*1e6/(nrow(pre)*output_rate))
maxout <- min(16000L,as.integer(affordable))
if(!is.finite(maxout)||maxout<10000L) {
 write_json(list(prior_spend_usd=prior_spend,remaining_usd=remaining,input_reserve_usd=input_reserve,affordable_output_tokens=affordable,decision="not submitted: cannot reserve both arms with at least 10000 output tokens per request"),"w07_diagnostics/budget_preflight.json",auto_unbox=TRUE,pretty=TRUE)
 stop("Both arms cannot be safely reserved under remaining pilot ceiling",call.=FALSE)
}
pre$max_output_tokens <- maxout
pre$max_cost_usd <- ((pre$input_tokens+1024)*input_rate_upper+maxout*output_rate)/1e6
reserve <- sum(pre$max_cost_usd)
write.csv(pre,"w07_diagnostics/preflight.csv",row.names=FALSE)
write_json(list(prior_spend_usd=prior_spend,remaining_usd=remaining,estimated_max_cost_usd=reserve,combined_max_cost_usd=prior_spend+reserve,ceiling_usd=ceiling,requests=20L,max_output_tokens=maxout,original_max_output_tokens=16000L,images_by_arm=as.list(tapply(pre$images,pre$arm,sum)),input_tokens_by_arm=as.list(tapply(pre$input_tokens,pre$arm,sum))),"w07_diagnostics/budget_preflight.json",auto_unbox=TRUE,pretty=TRUE)
stopifnot(is.finite(reserve),prior_spend+reserve<=ceiling+1e-9)
cat("Preflight PASS: 20 requests reserved USD",reserve,"; prior spend USD",prior_spend,"; output cap",maxout,"\n")
# One inference POST per article per arm, no paid retries, no reference labels.
ledger <- pre[,c("tag","arm","pilot_id","images")]
ledger$status <- "not_submitted"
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
       ledger$status[i] <- "completed"
     }else ledger$status[i] <- "invalid_extraction"
   }
 }
 write.csv(ledger,"w07_diagnostics/cost_ledger.csv",row.names=FALSE)
 cat(tag,ledger$status[i],"; cumulative combined cost upper USD",prior_spend+sum(ledger$cost_upper_usd),"\n")
 stopifnot(prior_spend+sum(ledger$cost_upper_usd)+sum(pre$max_cost_usd[ledger$status=="not_submitted"])<=ceiling+1e-9)
}
summary <- list(completed=sum(ledger$status=="completed"),submitted=sum(ledger$status!="not_submitted"),completed_by_arm=as.list(tapply(ledger$status=="completed",ledger$arm,sum)),images_by_arm=as.list(tapply(ledger$images,ledger$arm,sum)),cost_upper_by_arm=as.list(tapply(ledger$cost_upper_usd,ledger$arm,sum)),additional_cost_upper_usd=sum(ledger$cost_upper_usd),combined_cost_upper_usd=prior_spend+sum(ledger$cost_upper_usd))
write_json(summary,"w07_diagnostics/summary.json",auto_unbox=TRUE,pretty=TRUE)
cat("W07_MULTIMODAL_SUMMARY ",toJSON(summary,auto_unbox=TRUE),"\n",sep="")
stopifnot(all(ledger$status=="completed"))
