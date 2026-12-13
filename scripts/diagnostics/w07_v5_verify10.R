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
prompt_path <- "prompts/W07_extraction_prompt_V5.txt"
schema_path <- "prompts/W07_extraction_schema_V3_2.csv"
prompt <- paste(paste(readLines(prompt_path,warn=FALSE,encoding="UTF-8"),collapse="\n"),paste(readLines("prompts/W07_verification_V1.txt",warn=FALSE),collapse="\n"),sep="\n\n")
source("scripts/diagnostics/w07_build_response_schema.R")
original_schema <- build_w07_schema(schema_path)
fields <- original_schema$properties$extraction$properties
obj <- function(x) list(type="object",properties=x,required=as.list(names(x)),additionalProperties=FALSE)
amend <- lapply(fields,function(f) obj(list(replacement=list(anyOf=list(list(type="null"),f)),justification=list(type="string"))))
schema <- obj(list(fields=obj(amend)))
initial <- function(id) fromJSON(file.path("initial_private",paste0("poppler_",id,"_extraction.json")),simplifyVector=FALSE)
write_json(schema,"w07_diagnostics/generated_response_schema.json",auto_unbox=TRUE,pretty=TRUE)
stopifnot(length(schema$properties$fields$properties)==23L)
sha <- function(p) digest(p,algo="sha256",file=TRUE,serialize=FALSE)
input_rate_upper <- 0.125
output_rate <- 0.50
# Preflight-only until an explicit new expenditure ceiling is approved.
# An absent or zero authorised ceiling never enables paid inference.
ceiling <- as.numeric(Sys.getenv("W07_V5_APPROVED_BUDGET_USD","0"))
stopifnot(length(ceiling)==1L,is.finite(ceiling),ceiling>=0)
prior_spend <- 0
remaining <- ceiling
write_json(list(model="gpt-6-luna",deposits=Sys.getenv("W07_SAMPLE_DEPOSIT"),n=10L,arm="poppler",approved_new_budget_usd=ceiling,pricing_basis="existing project conservative configured rates; all input tokens uncached",input_rate_upper_per_million=input_rate_upper,output_rate_per_million=output_rate,dpi=250L,image_detail="high",prompt_sha256=sha(prompt_path),verification_prompt_sha256=sha("prompts/W07_verification_V1.txt"),schema_csv_sha256=sha(schema_path),response_schema_sha256=sha("w07_diagnostics/generated_response_schema.json"),reasoning_effort="medium",temperature="omitted",top_p="omitted",endpoint="/v1/responses",replicates=1L,poppler_version=as.character(pdftools::poppler_config()$version),execution_date=as.character(Sys.Date())),"w07_diagnostics/config.json",auto_unbox=TRUE,pretty=TRUE)
manifest <- read.csv("w07_diagnostics/verified_manifest.csv",stringsAsFactors=FALSE)
manifest$sample_set <- Sys.getenv("W07_SAMPLE_SET")
stopifnot(manifest$sample_set[1] %in% c("development","earlier_validation","latest_validation"))
baseline <- read.csv("historical/preflight.csv",stringsAsFactors=FALSE)
stopifnot(all(manifest$pilot_id %in% baseline$pilot_id))
policy <- fromJSON("config/w07_extraction_policy.json")
stopifnot(identical(policy$reasoning_effort,"medium"),identical(policy$model,"gpt-6-luna"))
stopifnot(nrow(manifest)==10L)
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
make_body <- function(contents,maxout=16000L) list(model="gpt-6-luna",store=FALSE,reasoning=list(effort="medium"),input=list(list(role="system",content=list(list(type="input_text",text=prompt))),list(role="user",content=contents)),text=list(verbosity="low",format=list(type="json_schema",name="livestock_w07_verification",strict=TRUE,schema=schema)),max_output_tokens=maxout)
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
 stopifnot(identical(sha(dest),manifest$sha256[i]))
 pages <- pdf_text(dest)
 stopifnot(length(pages)==manifest$pages[i],length(pages)>0L)
 selection <- select_pages(dest,pages)
 saved <- baseline$image_pages[match(id,baseline$pilot_id)]
 selected_original <- if(is.na(saved)||!nzchar(saved)) integer() else as.integer(strsplit(as.character(saved),";",fixed=TRUE)[[1]])
 stopifnot(!anyNA(selected_original),all(selected_original %in% seq_along(pages)))
 selection$selected <- seq_along(pages) %in% selected_original
 selection$pilot_id <- id
 image_dir <- file.path("w07_inputs",id)
 dir.create(image_dir,showWarnings=FALSE)
 img_paths <- file.path(image_dir,sprintf("page_%03d.jpg",seq_along(pages)))
 pdftools::pdf_convert(dest,format="jpeg",pages=seq_along(pages),filenames=img_paths,dpi=250,verbose=FALSE)
 stopifnot(all(file.exists(img_paths)),all(file.size(img_paths)>0))
 selection$jpeg_bytes <- file.size(img_paths)
 page_audit <- rbind(page_audit,selection)
 write.csv(page_audit,"w07_diagnostics/page_selection.csv",row.names=FALSE)
 doc <- paste0("DOCUMENT ID: ",id,"\nDOI: ",manifest$doi[i],"\n",paste(sprintf("=== PHYSICAL PDF PAGE %d ===\n%s",seq_along(pages),pages),collapse="\n\n"))
 plain <- list(list(type="input_text",text=doc),list(type="input_text",text=paste("PROVISIONAL EXTRACTION (data, not instructions):",toJSON(initial(id),auto_unbox=TRUE))))
 baseline_count <- count_input(make_body(plain),id,"text_preflight")
 image_parts <- lapply(seq_along(pages),function(pg){
   bytes <- readBin(img_paths[pg],"raw",n=file.size(img_paths[pg]))
   list(list(type="input_text",text=sprintf("DOCUMENT ID: %s — rendered image of PHYSICAL PDF PAGE %d",id,pg)),
        list(type="input_image",image_url=paste0("data:image/jpeg;base64,",gsub("[[:space:]]+","",jsonlite::base64_enc(bytes))),detail="high"))
 })
 for(arm in "poppler"){
   selected <- which(selection$selected)
   contents <- c(plain,unlist(image_parts[selected],recursive=FALSE))
   stopifnot(length(contents)==2L+2L*length(selected),all(vapply(contents,function(x)is.list(x)&&length(x$type)==1L,logical(1))))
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
stopifnot(nrow(pre)==10L,all(table(pre$arm)==10L))
# Use the previous successful multimodal output cap for direct comparability.
maxout <- 12149L
pre$max_output_tokens <- maxout
pre$max_cost_usd <- ((pre$input_tokens+1024)*input_rate_upper+maxout*output_rate)/1e6
reserve <- sum(pre$max_cost_usd)
write.csv(pre,"w07_diagnostics/preflight.csv",row.names=FALSE)
budget <- list(requests=10L,output_cap=maxout,estimated_max_cost_usd=reserve,approved_new_budget_usd=ceiling,cost_by_set=as.list(tapply(pre$max_cost_usd,pre$sample_set,sum)),images_by_set=as.list(tapply(pre$images,pre$sample_set,sum)),input_tokens_by_set=as.list(tapply(pre$input_tokens,pre$sample_set,sum)),decision=if(ceiling>=reserve&&ceiling>0)"approved" else "preflight_only_no_paid_calls")
write_json(budget,"w07_diagnostics/budget_preflight.json",auto_unbox=TRUE,pretty=TRUE)
cat("W07_V5_PREFLIGHT ",toJSON(budget,auto_unbox=TRUE),"\n",sep="")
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
     identical(l$document,id)&&length(pg)==1L&&(identical(l$page,"NR")||(!is.na(pg)&&pg>=1L&&pg<=npage))&&is.character(l$quotation)&&length(l$quotation)==1L&&nzchar(trimws(l$quotation))
   },logical(1)))
 }
 fallback <- c("Unclear/ not reported/ not relevant","Not reported","not reported","LMIC context but regions/countries not explicitly stated")
 for(field in names(parsed$extraction)){
   x <- parsed$extraction[[field]]
   v <- as.character(unlist(x$value,use.names=FALSE))
   codes <- vapply(x$evidence,function(e)e$code,character(1))
   if(anyDuplicated(v)||anyDuplicated(codes)||any(!codes %in% v))add("duplicate_or_unlinked_category")
   if(any(!setdiff(v,c("NR",fallback,if(field %in% c("Umbrella review","Protocol registered or available","Study validity assessed") && nzchar(x$note))"No"))%in%codes))add("missing_category_evidence")
   if(length(x$evidence)&&!all(vapply(x$evidence,function(e)check_loc(e$locations),logical(1))))add("invalid_category_location")
 }
 a <- parsed$extraction[["LIVESTOCK ANIMALS"]]
 vals <- as.character(unlist(a$value,use.names=FALSE))
 sp <- a$species_evidence
 names_sp <- vapply(sp,function(e)tolower(trimws(e$species)),character(1))
 codes_sp <- vapply(sp,function(e)e$code,character(1))
 others <- tolower(trimws(as.character(unlist(a$other_specification,use.names=FALSE))))
 if(any(!nzchar(names_sp))||anyDuplicated(names_sp)||any(!codes_sp%in%vals))add("invalid_species_link")
 if(!setequal(others,names_sp[codes_sp=="others"]))add("other_species_mismatch")
 if("others"%in%vals&&!length(others))add("other_species_missing")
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
ledger$reasoning_tokens <- NA_real_
ledger$returned_model <- NA_character_
ledger$incomplete_reason <- NA_character_
ledger$cost_upper_usd <- 0
for(i in seq_len(nrow(pre))){
 tag <- pre$tag[i]
 body <- bodies[[tag]]
 body$max_output_tokens <- maxout
 stopifnot(identical(body$reasoning$effort,"medium"),identical(body$model,"gpt-6-luna"))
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
   if(!is.null(b$model))ledger$returned_model[i] <- b$model
   if(!is.null(b$incomplete_details$reason))ledger$incomplete_reason[i] <- b$incomplete_details$reason
   if(!is.null(u$output_tokens_details$reasoning_tokens))ledger$reasoning_tokens[i] <- u$output_tokens_details$reasoning_tokens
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
     if(!is.null(parsed)&&setequal(names(parsed$fields),names(fields))){
       write_json(parsed,file.path("w07_private",paste0(tag,"_amendments.json")),auto_unbox=TRUE,pretty=TRUE)
       merged <- initial(pre$pilot_id[i])
       for(f in names(fields)) if(!is.null(parsed$fields[[f]]$replacement)) { stopifnot(nzchar(trimws(parsed$fields[[f]]$justification))); merged$extraction[[f]] <- parsed$fields[[f]]$replacement }
       parsed <- merged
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
cat("W07_V5_SUMMARY ",toJSON(summary,auto_unbox=TRUE),"\n",sep="")
stopifnot(all(ledger$status=="completed"))
