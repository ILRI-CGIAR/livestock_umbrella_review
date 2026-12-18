# Standalone, package-ready functions. No project-specific paths or credentials.
`%||%` <- function(x,y) if(is.null(x)||length(x)==0L) y else x
str1 <- function(x) if(length(x)==1L && is.character(x) && !is.na(x)) x else ""
utc <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ",tz="UTC")
sha <- function(x) digest::digest(x,algo="sha256",serialize=FALSE)
file_sha <- function(x) digest::digest(file=x,algo="sha256",serialize=FALSE)
normalise_doi <- function(x) {
 x <- tolower(trimws(as.character(x)))
 x <- sub("^(https?://(dx\\.)?doi\\.org/|doi:\\s*)","",x,perl=TRUE)
 x <- utils::URLdecode(x)
 x[is.na(x)|!grepl("^10\\.[0-9]{4,9}/[^[:space:]<>]+$",x)] <- NA_character_
 x
}
enc <- function(x) utils::URLencode(x,reserved=TRUE)
supp_config <- function(timeout=25, retries=2L, max_bytes=100*1024^2,
                         email=Sys.getenv("SUPP_CONTACT_EMAIL"), elsevier_key=Sys.getenv("SCOPUS_API_TOKEN"),
                         elsevier_insttoken=Sys.getenv("SCOPUS_INSTTOKEN"),
                         providers=c("crossref","epmc","figshare","datacite","elsevier","publisher","fulltext"),
                         pdf_dir=NULL) {
 stopifnot(timeout>0,retries>=1,max_bytes>0,all(providers %in% c("crossref","epmc","figshare","datacite","elsevier","publisher","fulltext")))
 list(timeout=timeout,retries=as.integer(retries),max_bytes=max_bytes,email=email,
      elsevier_key=elsevier_key,elsevier_insttoken=elsevier_insttoken,providers=unique(providers),pdf_dir=pdf_dir)
}
config_stamp <- function(cfg) list(version="0.3.0",code_sha256=sha(paste(vapply(list(normalise_doi,http,file_kind,explicit_supp,plos_supp,format_matches,supp_html_name,verified_supp_html,article_identity,discover_supp,fetch_candidate,save_payload,supp_retrieve),function(f)paste(deparse(body(f)),collapse="\n"),character(1)),collapse="\n")),providers=cfg$providers,timeout=cfg$timeout,
 retries=cfg$retries,max_bytes=cfg$max_bytes,elsevier_enabled=nzchar(cfg$elsevier_key),
 fulltext_enabled=!is.null(cfg$pdf_dir))
atomic_json <- function(x,path) {
 dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
 tmp <- tempfile(tmpdir=dirname(path))
 writeLines(jsonlite::toJSON(x,auto_unbox=TRUE,pretty=TRUE,null="null",na="null"),tmp,useBytes=TRUE)
 if(!file.rename(tmp,path)) {unlink(tmp);stop("Checkpoint write failed")}
}
# Fail closed for non-HTTP(S), credentials in URLs, and obvious local network targets.
public_url <- function(u) {
 if(!is.character(u)||length(u)!=1L||is.na(u)||!grepl("^https?://",u,ignore.case=TRUE)) return(FALSE)
 h <- tolower(sub("^https?://([^/?#]+).*$","\\1",u,ignore.case=TRUE))
 !grepl("@|^localhost(:|$)|^127\\.|^10\\.|^192\\.168\\.|^169\\.254\\.|^172\\.(1[6-9]|2[0-9]|3[01])\\.|^\\[|^0\\.|^metadata\\.",h)
}
http <- function(url,cfg,query=NULL,body=NULL,headers=list(),path=NULL) {
 if(!public_url(url)) return(list(ok=FALSE,code=0L,error="invalid_url"))
 # Never send Elsevier credentials to other hosts (including redirected hosts).
 if(length(headers)&&!grepl("^https://api\\.elsevier\\.com/",url)) return(list(ok=FALSE,code=0L,error="invalid_credential_host"))
 req <- httr2::request(url) |> httr2::req_user_agent(paste0("suppretrieval/0.3.0",if(nzchar(cfg$email))paste0(" (mailto:",cfg$email,")")else"")) |>
   httr2::req_timeout(cfg$timeout) |> httr2::req_retry(max_tries=cfg$retries) |> httr2::req_error(is_error=function(r) FALSE)
 if(length(query)) req <- do.call(httr2::req_url_query,c(list(req),query))
 if(!is.null(body)) req <- httr2::req_body_json(req,body,auto_unbox=TRUE)
 if(length(headers)) {req<-do.call(httr2::req_headers,c(list(req),headers)); req<-httr2::req_options(req,followlocation=FALSE)}
 res <- tryCatch(suppressWarnings(httr2::req_perform(req,path=path)),error=function(e) NULL)
 if(is.null(res)) return(list(ok=FALSE,code=0L,error="connection_or_timeout"))
 code <- httr2::resp_status(res)
 list(ok=code>=200L&&code<300L,code=code,error=if(code>=200L&&code<300L)""else paste0("http_",code),res=res)
}
json_body <- function(r) if(isTRUE(r$ok)) tryCatch(httr2::resp_body_json(r$res,simplifyVector=FALSE),error=function(e)NULL) else NULL
xml_body <- function(r,html=FALSE) if(isTRUE(r$ok)) tryCatch(if(html)xml2::read_html(httr2::resp_body_raw(r$res))else xml2::read_xml(httr2::resp_body_raw(r$res)),error=function(e)NULL) else NULL
safe_name <- function(x) {
 x <- basename(gsub("\\\\","/",utils::URLdecode(str1(x))))
 x <- gsub("[^A-Za-z0-9._-]","_",x)
 if(!nzchar(x)||x %in% c(".","..")) "supplement" else substr(x,1,180)
}
name_from_url <- function(url) safe_name(sub("[?#].*$","",url))
file_kind <- function(path,mime="") {
 if(!file.exists(path)||is.na(file.info(path)$size)||file.info(path)$size<1L) return("empty")
 con <- file(path,"rb");on.exit(close(con)); r <- readBin(con,"raw",n=1024)
 h <- paste(sprintf("%02x",as.integer(head(r,8))),collapse="")
 txt <- tolower(paste(rawToChar(r[as.integer(r)>0L & as.integer(r)<128L],multiple=TRUE),collapse=""))
 if(grepl("<error|<accessdenied|access denied|captcha|<service-error|<error-response|<service-response|<authentication-error|<error-message|just a moment|enable javascript|sign in to access|<title>\\s*(403|404|forbidden|not found)",txt,perl=TRUE))return("error_page")
 if(grepl("<!doctype html|<html",txt))return("html")
 if(startsWith(h,"25504446"))return("pdf")
 if(startsWith(h,"504b"))return("zip")
 if(startsWith(h,"d0cf11e0"))return("office")
 if(startsWith(h,"1f8b"))return("gzip")
 if(startsWith(h,"89504e47")||startsWith(h,"ffd8ff")||startsWith(h,"47494638")||startsWith(h,"49492a00")||startsWith(h,"4d4d002a"))return("image")
 if(grepl("text/(plain|csv|tab-separated-values)|application/(json|xml|csv)",mime,ignore.case=TRUE)&&all(as.integer(r)!=0L))return("text")
 if(all(as.integer(r)!=0L)&&!grepl("[^[:print:][:space:]]",txt))return("text")
 "unknown"
}
supp_marker <- function(x) grepl("supplement|supporting|additional.file|multimedia.appendix|moesm|[-_.]sup[-_.]|mmc[0-9]+|[-_.]s[0-9]+[_.]|/esm/|/supinfo/|/suppl/|type=supplementary|/s[0-9]+$",x,ignore.case=TRUE)
# A specific supplemental filename or DOI, rather than an article-level navigation label.
explicit_supp <- function(x) grepl("supplement|supporting|additional.file|moesm|mmc[0-9]+|[-_.]sup[-_.0-9]|sup[0-9]{3}|[-_.]s[0-9]{3}([_.]|$)|/supp-[0-9]+|/s[0-9]+$|downloadSupplement",x,ignore.case=TRUE)
plos_supp <- function(x) grepl("[.]s[0-9]{3}([.]|$|[?&/])",x,ignore.case=TRUE)
format_matches <- function(name,kind) {
 ext<-tolower(tools::file_ext(name))
 if(!nzchar(ext))return(TRUE)
 expected<-switch(ext,pdf="pdf",docx="zip",xlsx="zip",pptx="zip",zip="zip",doc="office",xls="office",ppt="office",html="html",htm="html",csv="text",tsv="text",txt="text",xml="text",json="text",tif="image",tiff="image",jpg="image",jpeg="image",png="image",gif="image",gz="gzip",NULL)
 is.null(expected)||kind%in%expected
}
file_ext <- function(x) grepl("\\.(html?|pdf|docx?|xlsx?|xlsm|csv|tsv|txt|rtf|zip|gz|pptx?|od[stp]|png|jpe?g|tiff?|svg|json|xml|r|sav|dta|mp4|mp3)([?#]|$)",x,ignore.case=TRUE)
# HTML downloads are unusually risky: a paper title may mention dietary supplementation.
# Only a structured standalone supplementary filename, not an arbitrary article title, qualifies.
supp_html_name <- function(x) {
 n<-tolower(safe_name(x))
 grepl("[.]html?$",n)&&grepl("(^supplement(ar(y|ies)|al)?([_.-]|[0-9])|^supporting[_.-](information|material)|^additional[_.-]file|[_.-]moesm[0-9]+[_.-]|[_.-]sup[_.-]?[0-9]{1,4}[_.-]|[_.-]s[0-9]{3}[_.-])",n,perl=TRUE)
}
verified_supp_html <- function(path,name,cand) {
 if(!supp_html_name(name))return(FALSE)
 # A concrete attachment path or an explicit JATS/repository association is required.
 if(!supp_html_name(name_from_url(cand$url))&&!grepl("/esm/|/supplemental/|/suppl_file/|downloadSupplement|/attachment/|/supinfo/",cand$url,ignore.case=TRUE)&&
    !cand$provider%in%c("epmc_archive","epmc_xml","figshare","figshare_linked","zenodo","dryad","crossref"))return(FALSE)
 x<-tryCatch(xml2::read_html(path),error=function(e)NULL)
 if(is.null(x))return(FALSE)
 # Reject journal article pages instead of data-only HTML attachments.
 if(length(xml2::xml_find_all(x,"//meta[translate(@name,'ABCDEFGHIJKLMNOPQRSTUVWXYZ','abcdefghijklmnopqrstuvwxyz')='citation_doi' or translate(@name,'ABCDEFGHIJKLMNOPQRSTUVWXYZ','abcdefghijklmnopqrstuvwxyz')='citation_title']")))return(FALSE)
 TRUE
}
article_identity <- function(x,doi,url="") {
 m<-xml2::xml_find_all(x,"//meta[@name and @content]")
 n<-tolower(xml2::xml_attr(m,"name"));v<-xml2::xml_attr(m,"content")
 ids<-v[n%in%c("citation_doi","dc.identifier","dc.identifier.doi","prism.doi")]
 ids<-normalise_doi(ids);ids<-ids[!is.na(ids)]
 if(length(ids))return(doi%in%ids)
 # A verified metadata route can still point at an article without citation meta.
 a<-xml2::xml_text(xml2::xml_find_all(x,"//*[local-name()='article-id' and @pub-id-type='doi']"))
 a<-normalise_doi(a);a<-a[!is.na(a)]
 if(length(a))return(doi%in%a)
 grepl(doi,tolower(utils::URLdecode(url)),fixed=TRUE)
}
candidate <- function(url,provider,name="",evidence="",auth=FALSE) list(url=url,provider=provider,name=name %||% "",evidence=evidence,auth=auth)
