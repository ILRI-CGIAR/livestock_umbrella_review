# Provider adapters return candidates plus explicit diagnostics; all routes are attempted.
discover_supp <- function(doi,cfg,stage_dir) {
 cands<-list(); notes<-list(); linked<-character(); publisher<-""; pmcid<-""
 add <- function(u,p,n="",e="",auth=FALSE) {
  # PLOS primary figures and tables are not supplementary files.
  if(startsWith(doi,"10.1371/") && p%in%c("publisher","publisher_meta","figshare","figshare_linked") &&
      !plos_supp(paste(u,n,e)) && !explicit_supp(n)) return(invisible(NULL))
  if(public_url(u)) cands[[length(cands)+1L]] <<- candidate(u,p,n,e,auth)
 }
 note <- function(p,status,detail="",n=0L) notes[[length(notes)+1L]] <<- list(provider=p,status=status,detail=detail,candidates=n)
 route <- function(p,fn) {
  before<-length(cands)
  tryCatch({detail<-fn();note(p,"checked",str1(detail),length(cands)-before)},
    error=function(e)note(p,"unresolved",conditionMessage(e),length(cands)-before))
 }
 need <- function(r) {if(!isTRUE(r$ok))stop(r$error,call.=FALSE);r}
 if("crossref" %in% cfg$providers) route("crossref",function(){
   z<-json_body(need(http(paste0("https://api.crossref.org/works/",enc(doi)),cfg,query=if(nzchar(cfg$email))list(mailto=cfg$email)else NULL)))$message
   if(is.null(z))stop("invalid_metadata")
   publisher<<-str1(z$publisher)
   for (rel in z$relation[intersect(names(z$relation),c("is-supplemented-by","isSupplementedBy"))]) for(a in rel) {
    if(tolower(str1(a[["id-type"]]))=="doi")linked<<-c(linked,normalise_doi(a$id))
    if(tolower(str1(a[["id-type"]]))=="uri")add(str1(a$id),"crossref","","explicit supplement relation")
   }
   "metadata_checked"
 })
 if("epmc" %in% cfg$providers) route("epmc",function(){
   z<-json_body(need(http("https://www.ebi.ac.uk/europepmc/webservices/rest/search",cfg,list(query=paste0('DOI:"',doi,'"'),format="json",resultType="core"))))
   if(is.null(z))stop("invalid_metadata")
   matches<-Filter(function(a) identical(normalise_doi(a$doi %||% ""),doi),z$resultList$result %||% list())
   if(!length(matches)) return("no_exact_match")
   a<-matches[[1]]; pmcid<<-str1(a$pmcid)
   if(!nzchar(pmcid)||!grepl("^PMC[0-9]+$",pmcid))return("no_pmcid")
   base<-paste0("https://www.ebi.ac.uk/europepmc/webservices/rest/",pmcid)
   xr<-http(paste0(base,"/fullTextXML"),cfg); x<-xml_body(xr)
   refs<-character()
   if(!is.null(x)){
    ns<-c(xlink="http://www.w3.org/1999/xlink")
    refs<-xml2::xml_attr(xml2::xml_find_all(x,"//*[local-name()='supplementary-material'][@xlink:href] | //*[local-name()='supplementary-material']//*[@xlink:href]",ns=ns),"xlink:href",ns=ns)
    refs<-unique(refs[!is.na(refs)&nzchar(refs)])
    for(u in refs[grepl("^https?://",refs)])add(u,"epmc_xml","","JATS supplementary-material")
   }
   if(str1(a$hasSuppl)=="Y"||length(refs)) {
     # Archive candidates carry explicit JATS names; extraction excludes ordinary figures.
     add(paste0(base,"/supplementaryFiles"),"epmc_archive",paste0(pmcid,".zip"),paste(basename(refs),collapse="|"))
   } else if(str1(a$hasSuppl)!="N") stop("supplement_availability_unknown")
   paste0("hasSuppl=",str1(a$hasSuppl),"; xml_http=",xr$code)
 })
 figshare_item <- function(id,source,expected_doi=NULL) {
   z<-json_body(need(http(paste0("https://api.figshare.com/v2/articles/",id),cfg)))
   if(is.null(z))stop("invalid_figshare_record")
   if(!is.null(expected_doi)&&!identical(normalise_doi(z$resource_doi %||% ""),expected_doi))return(invisible(FALSE))
   for(f in z$files %||% list()) {
    n<-str1(f$name)
    # Resource DOI alone associates a deposit; PLOS also deposits primary figures/tables.
    if(startsWith(doi,"10.1371/")&&!plos_supp(n)&&!explicit_supp(n))next
    add(str1(f$downloadUrl %||% f$download_url),source,n,"exact associated repository record")
   }
 }
 if("figshare"%in%cfg$providers)route("figshare",function(){
   z<-json_body(need(http("https://api.figshare.com/v2/articles/search",cfg,body=list(resource_doi=doi,page_size=100))))
   if(is.null(z))stop("invalid_metadata")
   for(a in z) if(!is.null(a$id)) figshare_item(a$id,"figshare",doi)
   if(length(z)>=100L)stop("result_limit_reached")
   "exact_resource_doi_search"
 })
 if("datacite"%in%cfg$providers)route("datacite",function(){
   z<-json_body(need(http("https://api.datacite.org/dois",cfg,query=list(query=paste0('relatedIdentifiers.relatedIdentifier:"',doi,'"'),"page[size]"=100))))
   if(is.null(z))stop("invalid_metadata")
   for(a in z$data %||% list()) {
    rel<-a$attributes$relatedIdentifiers %||% list()
    if(any(vapply(rel,function(b) str1(b$relationType)=="IsSupplementTo"&&identical(normalise_doi(b$relatedIdentifier %||% ""),doi),logical(1))))linked<<-c(linked,normalise_doi(a$id))
   }
   if(length(z$data)>=100L)stop("result_limit_reached")
   "exact_supplement_relation_checked"
 })
 for(d in unique(na.omit(linked))) route("linked_repository",function(){
   if(grepl("^10\\.5281/zenodo\\.[0-9]+$",d)){
    id<-sub("^.*\\.","",d);z<-json_body(need(http(paste0("https://zenodo.org/api/records/",id),cfg)))
    if(is.null(z))stop("invalid_zenodo_record")
    for(f in z$files%||%list())add(str1(f$links$self %||% f$links$download),"zenodo",str1(f$key),"explicit supplementary DOI relation")
   }else if(grepl("^10\\.5061/dryad\\.",d)){
    base<-paste0("https://datadryad.org/api/v2/datasets/",enc(paste0("doi:",d)))
    z<-json_body(need(http(base,cfg)));if(is.null(z))stop("invalid_dryad_record")
    add(paste0(base,"/download"),"dryad","dataset.zip","explicit supplementary DOI relation")
   }else if(grepl("^10\\.6084/m9\\.figshare\\.[0-9]+",d)){
     id<-sub("^10\\.6084/m9\\.figshare\\.([0-9]+).*$","\\1",d);figshare_item(id,"figshare_linked")
   }else stop("unsupported_repository_doi")
   "linked_repository_checked"
 })
 if("elsevier"%in%cfg$providers && (grepl("elsevier",publisher,ignore.case=TRUE)||grepl("^10\\.(1016|3168)/",doi)))route("elsevier",function(){
   if(!nzchar(cfg$elsevier_key))stop("api_key_unavailable")
   hdr<-list("X-ELS-APIKey"=cfg$elsevier_key,Accept="text/xml")
   if(nzchar(cfg$elsevier_insttoken))hdr[["X-ELS-Insttoken"]]<-cfg$elsevier_insttoken
   x<-xml_body(need(http(paste0("https://api.elsevier.com/content/object/doi/",doi),cfg,query=list(view="META"),headers=hdr)))
   if(is.null(x))stop("invalid_attachment_metadata")
   for(a in xml2::xml_find_all(x,"//*[local-name()='attachment']")){
    field<-function(k)str1(xml2::xml_text(xml2::xml_find_first(a,paste0("./*[local-name()='",k,"']"))))
    n<-field("filename");type<-field("type");ref<-field("ref");u<-field("url")
    if(explicit_supp(paste(n,type,ref))||grepl("supplement|multimedia",type,ignore.case=TRUE)){
     # Prefer concrete publisher filenames; API object URLs may return metadata wrappers.
     if(!file_ext(n)&&file_ext(ref))n<-ref
     if(public_url(u)) {
       if(grepl("^https://api[.]elsevier[.]com/",u)){
         # Documented object retrieval returns the object when a metadata view is not requested.
         u<-sub("[?&]view=[^&]*","",u,ignore.case=TRUE)
         add(u,"elsevier",n,"attachment metadata",TRUE)
       }else add(u,"elsevier_public",n,"attachment metadata")
     }
     # An exact attachment ref from publisher metadata, never guessed numeric filenames.
     if(grepl("^1-s2[.]0-[A-Za-z0-9-]+-mmc[0-9]+[.][A-Za-z0-9]+$",n,ignore.case=TRUE))
       add(paste0("https://ars.els-cdn.com/content/image/",n),"elsevier_public",n,"exact attachment filename")
    }
   }
   "attachment_metadata_checked"
 })
 if("publisher"%in%cfg$providers)route("publisher",function(){
   r<-need(http(paste0("https://doi.org/",doi),cfg));x<-xml_body(r,TRUE)
   if(is.null(x))stop("invalid_landing_page")
   base<-httr2::resp_url(r$res)
   for(a in xml2::xml_find_all(x,"//a[@href]")){
     href<-str1(xml2::xml_attr(a,"href"));label<-str1(xml2::xml_text(a,trim=TRUE))
     if(!nzchar(href)||startsWith(href,"#"))next
     u<-xml2::url_absolute(href,base)
     # Require a concrete file or known file endpoint, not generic navigation tabs.
     concrete<-file_ext(u)||grepl("downloadSupplement|/supp-[0-9]+$|article/file\\?|/esm/|/supinfo/[^/?]+|/attachment/[^/?]+|type=supplementary|/suppl_file/|/media/[^/?]+|/s[0-9]+$",u,ignore.case=TRUE)
     # Recognise Cambridge sup001, Wiley downloadSupplement?file=, PeerJ supplement DOI,
     # Springer MOESM, JOGH s001, Oxford supplementary-data and Elsevier mmc links.
     n<-name_from_url(u)
     if(grepl("[?&]file=",u,ignore.case=TRUE))n<-safe_name(sub(".*[?&]file=([^&]+).*","\\1",u,ignore.case=TRUE))
     if(startsWith(doi,"10.1371/")){
       if(concrete&&plos_supp(u))add(u,"publisher",n,"explicit PLOS supporting information")
     }else if(concrete&&(explicit_supp(paste(u,label))||explicit_supp(paste(xml2::xml_attr(xml2::xml_parent(a),"class"),xml2::xml_attr(xml2::xml_parent(a),"id"))))){
       if(grepl("peerj[.]com/.*/supp-[0-9]+$|doi[.]org/10[.]7717/.*/supp-[0-9]+$",u,ignore.case=TRUE)){
         # Supplemental DOI page may itself contain a concrete download link.
         sr<-http(u,cfg);sx<-xml_body(sr,TRUE)
         if(!is.null(sx))for(sa in xml2::xml_find_all(sx,"//a[@href]")){
           su<-xml2::url_absolute(str1(xml2::xml_attr(sa,"href")),httr2::resp_url(sr$res))
           if(file_ext(su)&&grepl("download|supp",paste(su,xml2::xml_text(sa)),ignore.case=TRUE))add(su,"publisher",name_from_url(su),"explicit PeerJ supplementary record")
         }
       }else add(u,"publisher",n,paste0("article link: ",substr(label,1,160)))
     }
   }
   # Explicit supplemental material meta tags.
   for(m in xml2::xml_find_all(x,"//meta[@name and @content]")){
     n<-str1(xml2::xml_attr(m,"name"));u<-str1(xml2::xml_attr(m,"content"))
     if(supp_marker(n)&&public_url(u))add(u,"publisher_meta",name_from_url(u),"supplementary metadata")
   }
   "landing_page_checked"
 })
 if("fulltext"%in%cfg$providers && !is.null(cfg$pdf_dir))route("fulltext",function(){
   p<-file.path(cfg$pdf_dir,paste0(sha(doi),".pdf"));if(!file.exists(p))return("no_local_pdf")
   if(!nzchar(Sys.which("pdftotext")))stop("pdftotext_unavailable")
   t<-tempfile(); on.exit(unlink(t)); if(system2("pdftotext",c(shQuote(p),shQuote(t)),stdout=FALSE,stderr=FALSE)!=0L)stop("pdf_conversion_failed")
   lines<-readLines(t,warn=FALSE);for(l in lines[supp_marker(lines)]){
    m<-regmatches(l,gregexpr("https?://[^[:space:]<>]+",l,perl=TRUE))[[1]]
    for(u in m)if(file_ext(u)||supp_marker(u))add(u,"fulltext",name_from_url(u),"explicit supplementary URL on local PDF line")
   }
   "local_pdf_checked"
 })
 list(candidates=cands,diagnostics=notes,publisher=publisher,pmcid=pmcid,linked_dois=unique(na.omit(linked)))
}
