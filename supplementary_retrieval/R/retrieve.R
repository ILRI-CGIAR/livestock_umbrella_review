# Validation of downloaded bytes; provenance is saved even for failed candidates.
save_payload <- function(tmp, name, mime, cand, folder, cfg) {
 kind<-file_kind(tmp,mime)
 size<-file.info(tmp)$size
 if(kind %in% c("empty","error_page","unknown")||is.na(size)||size>cfg$max_bytes)
   return(list(status="rejected",reason=paste0("invalid_or_oversize_",kind),candidate=cand))
 nm<-safe_name(name)
 # HTML is allowed only for explicitly identified .html supplemental objects; generic landing pages are rejected.
 if(kind=="html"&&(!grepl("[.]html?$",nm,ignore.case=TRUE)||!explicit_supp(nm)))
   return(list(status="rejected",reason="unverified_html",candidate=cand))
 if(!format_matches(nm,kind))
   return(list(status="rejected",reason=paste0("filename_payload_mismatch_",kind),candidate=cand))
 # An API wrapper or generic f.txt cannot establish successful multimedia retrieval.
 if(kind=="text"&&cand$provider=="elsevier"&&(!grepl("[.](txt|csv|tsv|r|xml|json)$",nm,ignore.case=TRUE)||!explicit_supp(nm)))
   return(list(status="rejected",reason="ambiguous_elsevier_text",candidate=cand))
 archive_members<-character()
 if(kind=="zip") {
   zi<-tryCatch(utils::unzip(tmp,list=TRUE),error=function(e)NULL)
   if(is.null(zi))return(list(status="rejected",reason="unreadable_zip",candidate=cand))
   if(any(zi$Name=="[Content_Types].xml")){
     if(any(grepl("^word/",zi$Name)))kind<-"docx"
     else if(any(grepl("^xl/",zi$Name)))kind<-"xlsx"
     else if(any(grepl("^ppt/",zi$Name)))kind<-"pptx"
   }else archive_members<-zi$Name[!grepl("/$",zi$Name)&zi$Length>0&!grepl("^(__MACOSX/|[.]DS_Store$)",zi$Name)]
 }
 if(kind%in%c("docx","xlsx","pptx")&&file_ext(nm)&&tolower(tools::file_ext(nm))!=kind)
   return(list(status="rejected",reason="office_archive_extension_mismatch",candidate=cand))
 hash<-file_sha(tmp)
 if(!file_ext(nm)) {
   ext<-switch(kind,pdf="pdf",zip=if(grepl("wordprocessingml",mime))"docx"else if(grepl("spreadsheetml",mime))"xlsx"else"zip",
                office="ole",gzip="gz",image="image",text="txt",docx="docx",xlsx="xlsx",pptx="pptx",html="html","bin")
   nm<-paste0(nm,".",ext)
 }
 dir.create(file.path(folder,"files"),showWarnings=FALSE,recursive=TRUE)
 existing<-list.files(file.path(folder,"files"),pattern=paste0("^",hash,"_"),full.names=TRUE)
 target<-file.path(folder,"files",paste0(hash,"_",nm))
 if(length(existing)){
   target<-existing[1]
   if(!identical(file_sha(target),hash))stop("Existing file hash mismatch")
 } else if(!file.copy(tmp,target,overwrite=FALSE)) stop("File copy failed")
 list(status="downloaded",candidate=cand,file=file.path("files",basename(target)),sha256=hash,bytes=size,kind=kind,original_name=nm,archive_members=as.list(archive_members),archive_member_count=length(archive_members))
}
fetch_candidate <- function(cand,folder,cfg) {
 tmp<-tempfile();on.exit(unlink(tmp))
 hdr<-list()
 if(isTRUE(cand$auth)){hdr<-list("X-ELS-APIKey"=cfg$elsevier_key,Accept="*/*");if(nzchar(cfg$elsevier_insttoken))hdr[["X-ELS-Insttoken"]]<-cfg$elsevier_insttoken}
 r<-http(cand$url,cfg,headers=hdr,path=tmp)
 if(!isTRUE(r$ok))return(list(list(status="failed",reason=r$error,http_status=r$code,candidate=cand)))
 mime<-str1(httr2::resp_header(r$res,"content-type"));name<-cand$name
 disp<-str1(httr2::resp_header(r$res,"content-disposition"))
 if(grepl("filename=",disp,ignore.case=TRUE)){
   dn<-sub('.*filename="?([^";]+).*','\\1',disp,ignore.case=TRUE)
   if(!file_ext(name)||(!grepl("^f([.]txt)?$",dn,ignore.case=TRUE)&&format_matches(dn,file_kind(tmp,mime))))name<-dn
 }
 if(!nzchar(name))name<-name_from_url(cand$url)
 if(cand$provider!="epmc_archive") return(list(save_payload(tmp,name,mime,cand,folder,cfg)))
 if(file_kind(tmp,mime)!="zip")return(list(list(status="rejected",reason="invalid_epmc_archive",candidate=cand)))
 info<-tryCatch(utils::unzip(tmp,list=TRUE),error=function(e)NULL)
 if(is.null(info))return(list(list(status="rejected",reason="unreadable_epmc_archive",candidate=cand)))
 refs<-strsplit(cand$evidence,"|",fixed=TRUE)[[1]]
 results<-list()
 for(i in seq_len(nrow(info))){
   n<-info$Name[i]
   # Extract only explicit JATS references or recognisable supplementary filenames.
   if(!(basename(n)%in%refs||(!length(refs[nzchar(refs)])&&explicit_supp(basename(n))))||grepl("/$",n)||info$Length[i]<=0||info$Length[i]>cfg$max_bytes)next
   # Read a single entry rather than extracting paths supplied by the archive.
   out<-tempfile()
   ok<-tryCatch({con<-unz(tmp,n,open="rb");dest<-file(out,"wb")
     repeat{b<-readBin(con,"raw",n=65536L);if(!length(b))break;writeBin(b,dest)}
     close(dest);close(con);TRUE},error=function(e)FALSE)
   item<-cand;item$name<-basename(n);item$evidence<-paste("archive member",n)
   if(ok)results[[length(results)+1L]]<-save_payload(out,basename(n),"",item,folder,cfg)
   else results[[length(results)+1L]]<-list(status="failed",reason="archive_member_read_failed",candidate=item)
   unlink(out)
 }
 if(!length(results))results<-list(list(status="unresolved",reason="no_verified_supplement_members",candidate=cand))
 results
}
verified_checkpoint <- function(x,folder,doi,stamp) {
 if(is.null(x)||!identical(x$schema,"suppretrieval-doi-v1")||!identical(x$doi,doi)||!identical(x$config_sha256,stamp)||!isTRUE(x$finished))return(FALSE)
 all(vapply(Filter(function(a)identical(a$status,"downloaded"),x$downloads%||%list()),function(a){
   f<-file.path(folder,a$file);file.exists(f)&&identical(file_sha(f),a$sha256)
 },logical(1)))
}
supp_retrieve <- function(doi,output_dir="supplementary-output",config=supp_config(),retry=FALSE) {
 stopifnot(length(doi)==1L)
 original<-doi;doi<-normalise_doi(doi)
 if(is.na(doi))stop("Invalid DOI",call.=FALSE)
 folder<-file.path(output_dir,"records",sha(doi));dir.create(folder,recursive=TRUE,showWarnings=FALSE)
 stamp<-sha(jsonlite::toJSON(config_stamp(config),auto_unbox=TRUE))
 paths<-sort(list.files(folder,pattern="^attempt-[0-9]+\\.json$",full.names=TRUE),decreasing=TRUE)
 prior<-if(length(paths))tryCatch(jsonlite::fromJSON(paths[1],simplifyVector=FALSE),error=function(e)NULL)else NULL
 if(!retry&&verified_checkpoint(prior,folder,doi,stamp))return(prior)
 attempt<-length(paths)+1L
 path<-file.path(folder,sprintf("attempt-%06d.json",attempt))
 result<-list(schema="suppretrieval-doi-v1",doi=doi,original_doi=original,doi_sha256=sha(doi),attempt=attempt,
              config=config_stamp(config),config_sha256=stamp,started_at=utc(),finished=FALSE,
              diagnostics=list(),candidates=list(),downloads=list(),status="running")
 atomic_json(result,path)
 # Retain previously verified payloads, while re-running discovery to check for missing files.
 d<-discover_supp(doi,config,folder);result$diagnostics<-d$diagnostics;result$publisher<-d$publisher
 result$pmcid<-d$pmcid;result$linked_dois<-d$linked_dois;result$candidates<-d$candidates
 atomic_json(result,path)
 seen<-character()
 for(cand in d$candidates){
   key<-paste(cand$url,cand$auth)
   if(key%in%seen)next
   seen<-c(seen,key)
   prev<-if(is.null(prior)||!identical(prior$config_sha256,stamp))list()else Filter(function(a)identical(a$status,"downloaded")&&identical(a$candidate$url,cand$url),prior$downloads%||%list())
   prev<-Filter(function(a){f<-file.path(folder,a$file);file.exists(f)&&identical(file_sha(f),a$sha256)},prev)
   # An archive may contain additional files, so its previous member results are not sufficient for reuse.
   got<-if(length(prev)&&cand$provider!="epmc_archive") prev else tryCatch(fetch_candidate(cand,folder,config),error=function(e)list(list(candidate=cand,status="failed",reason="download_processing_error")))
   result$downloads<-c(result$downloads,got);atomic_json(result,path)
 }
 ok<-Filter(function(a)identical(a$status,"downloaded"),result$downloads)
 bad<-Filter(function(a)!identical(a$status,"downloaded"),result$downloads)
 result$files_retrieved<-length(unique(vapply(ok,function(a)a$sha256,character(1))))
 result$archive_member_count<-sum(vapply(ok[!duplicated(vapply(ok,function(a)a$sha256,character(1)))],function(a)as.numeric(a$archive_member_count%||%0),numeric(1)))
 result$candidates_identified<-length(unique(vapply(d$candidates,function(a)a$url,character(1))))
 unresolved<-any(vapply(d$diagnostics,function(a)identical(a$status,"unresolved"),logical(1)))
 result$status<-if(length(ok))if(length(bad)||unresolved)"retrieved_with_unresolved_routes"else"retrieved_all_identified"
 else if(length(d$candidates))"identified_not_retrieved"else if(unresolved)"unable_to_assess"else"none_found"
 result$finished<-TRUE;result$finished_at<-utc();atomic_json(result,path)
 result
}
supp_batch <- function(dois,output_dir="supplementary-output",config=supp_config(),retry=FALSE,workers=1L) {
 raw<-as.character(dois); vals<-normalise_doi(raw); valid<-unique(vals[!is.na(vals)])
 dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
 input_hash<-sha(paste(raw,collapse="\n"))
 run_id<-paste0(format(Sys.time(),"%Y%m%dT%H%M%S",tz="UTC"),"-",substr(input_hash,1,12),"-",Sys.getpid())
 run<-file.path(output_dir,"runs",run_id);dir.create(run,recursive=TRUE)
 atomic_json(list(input=raw,input_sha256=input_hash,valid=valid,invalid=raw[is.na(vals)]),file.path(run,"input.json"))
 # Progress is incremental and the public summary has no bibliographic identifiers.
 results<-list()
 manifest<-function(finished=FALSE){
   statuses<-vapply(results,function(x)x$status,character(1))
   count<-table(statuses)
   p<-list(schema="suppretrieval-progress-v1",run_id=run_id,input_count=length(raw),valid_unique=length(valid),
     invalid_count=sum(is.na(vals)),duplicate_count=sum(!is.na(vals))-length(valid),completed=length(results),
     pending=length(valid)-length(results),finished=finished,status_counts=as.list(count),
     papers_with_downloads=sum(vapply(results,function(x)(x$files_retrieved%||%0)>0,logical(1))),
     files=sum(vapply(results,function(x)as.numeric(x$files_retrieved%||%0),numeric(1))),updated_at=utc(),
     config=config_stamp(config))
   atomic_json(p,file.path(run,"progress.json"));atomic_json(p,file.path(output_dir,"progress.json"))
   p
 }
 manifest();workers<-max(1L,as.integer(workers))
 if(length(valid))for(start in seq(1L,length(valid),by=workers)){
   batch<-valid[start:min(start+workers-1L,length(valid))]
   one<-function(d)tryCatch(supp_retrieve(d,output_dir,config,retry),error=function(e)list(doi=d,status="technical_failure",files_retrieved=0L))
   chunk<-if(workers>1L&&.Platform$OS.type!="windows")parallel::mclapply(batch,one,mc.cores=workers,mc.preschedule=FALSE)else lapply(batch,one)
   chunk<-lapply(chunk,function(x)if(is.list(x)&&!is.null(x$status))x else list(status="technical_failure",files_retrieved=0L))
   results<-c(results,chunk)
   p<-manifest();cat(sprintf("Progress: %d/%d; papers with valid downloads: %d\n",p$completed,p$valid_unique,p$papers_with_downloads));flush.console()
 }
 atomic_json(results,file.path(run,"results.json"));manifest(TRUE)
}
