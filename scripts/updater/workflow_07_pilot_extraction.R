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
write_json(list(model="gpt-6-luna",deposit="24890856",n=10L,budget_usd=0.30,prompt_sha256=sha("prompts/W07_extraction_prompt_V1_rev4.txt"),schema_sha256=sha("prompts/w07_extraction_response_schema.json")), "w07_diagnostics/config.json",auto_unbox=TRUE,pretty=TRUE)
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
bodies <- vector("list",10)
pre <- manifest[,c("pilot_id","pages","sha256")]
pre$extracted_pages <- NA_integer_
pre$input_tokens <- NA_real_
pre$max_cost_usd <- NA_real_
api <- function(path) request(paste0("https://api.openai.com",path)) |> req_auth_bearer_token(key) |> req_timeout(600)
maxout <- 16000L
for(i in seq_len(10)) {
 dest <- file.path("w07_inputs",paste0(manifest$pilot_id[i],".pdf"))
 stopifnot(file.copy(candidates[matches[i]],dest,overwrite=FALSE),identical(sha(dest),manifest$sha256[i]))
 pages <- pdf_text(dest)
 stopifnot(length(pages)==manifest$pages[i],all(nchar(trimws(pages))>0))
 pre$extracted_pages[i] <- length(pages)
 doc <- paste0("DOCUMENT ID: ",manifest$pilot_id[i],"\nDOI: ",manifest$doi[i],"\n",paste(sprintf("=== PHYSICAL PDF PAGE %d ===\n%s",seq_along(pages),pages),collapse="\n\n"))
 bodies[[i]] <- list(model="gpt-6-luna",store=FALSE,reasoning=list(effort="low"),input=list(list(role="system",content=list(list(type="input_text",text=prompt))),list(role="user",content=list(list(type="input_text",text=doc)))),text=list(verbosity="low",format=list(type="json_schema",name="livestock_w07_extraction",strict=TRUE,schema=schema)),max_output_tokens=maxout)
 # Count actual input including the strict schema; fail closed rather than assume compression or caching.
 cnt <- tryCatch(req_perform(api("/v1/responses/input_tokens") |> req_body_json(bodies[[i]][c("model","input","reasoning","text")],auto_unbox=TRUE)) |> resp_body_json(simplifyVector=TRUE),error=function(e) NULL)
 if(is.null(cnt) || length(cnt$input_tokens)!=1L || !is.finite(cnt$input_tokens)) {
   # Conservative byte upper bound, including serialization overhead.
   pre$input_tokens[i] <- nchar(toJSON(bodies[[i]],auto_unbox=TRUE),type="bytes")+1024
 } else pre$input_tokens[i] <- cnt$input_tokens+1024
 pre$max_cost_usd[i] <- (pre$input_tokens[i]*0.125+maxout*0.5)/1e6
 write.csv(pre,"w07_diagnostics/preflight.csv",row.names=FALSE)
 cat("Preflight",manifest$pilot_id[i],":",length(pages),"pages; cumulative reserve USD",sum(pre$max_cost_usd,na.rm=TRUE),"\n")
}
reserve <- sum(pre$max_cost_usd)
write_json(list(estimated_max_cost_usd=reserve,ceiling_usd=0.30,requests=10L,max_output_tokens=maxout), "w07_diagnostics/budget_preflight.json",auto_unbox=TRUE,pretty=TRUE)
stopifnot(is.finite(reserve),reserve<=0.30)
# No human reference values are included in model requests.
# Exactly one POST per record; no automatic retries of paid requests.
ledger <- data.frame(pilot_id=manifest$pilot_id,status="not_submitted",input_tokens=NA_real_,cached_tokens=NA_real_,output_tokens=NA_real_,cost_upper_usd=0)
for(i in seq_len(10)) {
 id <- manifest$pilot_id[i]
 ledger$status[i] <- "submitted"
 ledger$cost_upper_usd[i] <- pre$max_cost_usd[i]
 write.csv(ledger,"w07_diagnostics/cost_ledger.csv",row.names=FALSE)
 response <- tryCatch(req_perform(api("/v1/responses") |> req_body_json(bodies[[i]],auto_unbox=TRUE) |> req_error(is_error=function(resp) FALSE)),error=function(e) NULL)
 if(is.null(response)) {
   ledger$status[i] <- "transport_failure_reserved"
 } else {
   raw <- resp_body_string(response)
   writeLines(raw,file.path("w07_private",paste0(id,"_raw.json")),useBytes=TRUE)
   b <- tryCatch(fromJSON(raw,simplifyVector=FALSE),error=function(e) NULL)
   u <- b$usage
   if(!is.null(u$input_tokens)&&!is.null(u$output_tokens)) {
     cached <- if(is.null(u$input_tokens_details$cached_tokens)) 0 else u$input_tokens_details$cached_tokens
     ledger$input_tokens[i] <- u$input_tokens
     ledger$cached_tokens[i] <- cached
     ledger$output_tokens[i] <- u$output_tokens
     ledger$cost_upper_usd[i] <- ((u$input_tokens-cached)*0.125+cached*0.01+u$output_tokens*0.5)/1e6
   }
   ledger$status[i] <- "response_failure"
   if(resp_status(response)==200L && identical(b$status,"completed") && is.character(b$model) && startsWith(b$model,"gpt-6-luna")) {
     out <- unlist(lapply(b$output,function(o) if(identical(o$type,"message")) lapply(o$content,function(c) if(identical(c$type,"output_text")) c$text else NULL) else NULL),use.names=FALSE)
     parsed <- tryCatch(fromJSON(paste(out,collapse=""),simplifyVector=FALSE),error=function(e) NULL)
     if(!is.null(parsed)&&setequal(names(parsed$extraction),names(schema$properties$extraction$properties))) {
       write_json(parsed,file.path("w07_private",paste0(id,"_extraction.json")),auto_unbox=TRUE,pretty=TRUE)
       ledger$status[i] <- "completed"
     } else ledger$status[i] <- "invalid_extraction"
   }
 }
 write.csv(ledger,"w07_diagnostics/cost_ledger.csv",row.names=FALSE)
 cat(id,ledger$status[i],"; cumulative conservative cost USD",sum(ledger$cost_upper_usd),"\n")
 stopifnot(sum(ledger$cost_upper_usd)+sum(pre$max_cost_usd[ledger$status=="not_submitted"])<=0.30+1e-9)
}
write_json(list(completed=sum(ledger$status=="completed"),submitted=sum(ledger$status!="not_submitted"),cost_upper_usd=sum(ledger$cost_upper_usd)), "w07_diagnostics/summary.json",auto_unbox=TRUE,pretty=TRUE)
stopifnot(all(ledger$status=="completed"))
