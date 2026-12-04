# Adapted from LivingEvidenceMap main W02, blob bb54b49a2e9e9a1b062d45921d81aecf77106916
`%||%` <- function(x,y) if(is.null(x)) y else x
now_utc <- function() format(Sys.time(),tz="UTC",format="%Y-%m-%dT%H:%M:%SZ")

clean_text <- function(x){
  if(is.null(x)||!length(x)) return(NULL)
  s <- trimws(gsub("[[:space:]]+"," ",as.character(x[[1L]])))
  if(is.na(s)||!nzchar(s)) NULL else s
}
norm_doi <- function(x){
  s <- clean_text(x)
  if(is.null(s)) return(NULL)
  s <- tolower(s)
  s <- sub("^https?://(dx\\.)?doi\\.org/","",s,perl=TRUE)
  s <- sub("^doi:\\s*","",s,perl=TRUE)
  s <- sub("[[:space:]]+$","",s)
  s <- sub("[[:space:][:punct:]]+$","",s)
  if(!nzchar(s)) NULL else s
}
norm_title <- function(x){
  s <- clean_text(x)
  if(is.null(s)) return(NULL)
  s <- iconv(s,from="",to="ASCII//TRANSLIT",sub="")
  if(is.na(s)) return(NULL)
  s <- tolower(s)
  s <- trimws(gsub("[^a-z0-9]+"," ",s))
  if(!nzchar(s)) NULL else s
}
title_similarity <- function(a,b){
  aa <- norm_title(a); bb <- norm_title(b)
  if(is.null(aa)||is.null(bb)) return(NA_real_)
  1 - stringdist(aa,bb,method="jw",p=0.1)
}
clean_abstract <- function(x){
  s <- clean_text(x)
  if(is.null(s)) return(NULL)
  s <- gsub("<!\\[CDATA\\[(.*?)\\]\\]>","\\1",s,perl=TRUE)
  s <- gsub("<[^>]+>"," ",s,perl=TRUE)
  s <- gsub("&amp;","&",s,fixed=TRUE)
  s <- gsub("&lt;","<",s,fixed=TRUE)
  s <- gsub("&gt;",">",s,fixed=TRUE)
  s <- gsub("&quot;","\"",s,fixed=TRUE)
  s <- gsub("&#39;","'",s,fixed=TRUE)
  s <- trimws(gsub("[[:space:]]+"," ",s))
  if(!nzchar(s)) NULL else substr(s,1L,12000L)
}
is_missing <- function(x) is.null(clean_text(x))

clean_keyword_values <- function(x){
  vals <- character()
  walk <- function(z,nm=NULL){
    if(is.null(z)) return(invisible(NULL))
    if(is.atomic(z) && !is.list(z)){
      zz <- as.character(z)
      zz <- zz[!is.na(zz)]
      if(length(zz)) vals <<- c(vals,zz)
      return(invisible(NULL))
    }
    if(!is.list(z)) return(invisible(NULL))
    nms <- names(z)
    if(!is.null(nms)){
      preferred <- intersect(c("$","#text","text","value","keyword"),nms)
      if(length(preferred)){
        for(k in preferred) walk(z[[k]],k)
        return(invisible(NULL))
      }
      for(k in seq_along(z)){
        key <- nms[[k]] %||% ""
        if(grepl("^@",key) || key %in% c("code","id")) next
        walk(z[[k]],key)
      }
    } else {
      for(v in z) walk(v)
    }
    invisible(NULL)
  }
  walk(x)
  vals <- trimws(gsub("[[:space:]]+"," ",vals))
  vals <- vals[nzchar(vals)]
  if(!length(vals)) return(character())
  vals[!duplicated(tolower(vals))]
}
keywords_missing <- function(x) length(clean_keyword_values(x))==0L

retained_scopus_eid <- function(r){
  mans <- r$manifestations %||% list()
  vals <- character()
  for(m in mans){
    if(!identical(tolower(clean_text(m$source) %||% ""), "scopus")) next
    mm <- m$manifestation_metadata %||% list()
    ids <- mm$identifiers %||% list()
    sid <- mm$source_identity %||% list()
    cand <- c(
      clean_text(sid$scopus_eid),
      clean_text(ids$scopus_eid)
    )
    cand <- cand[!vapply(cand,is.null,logical(1))]
    if(length(cand)) vals <- c(vals,as.character(cand))
  }
  vals <- unique(trimws(vals[nzchar(trimws(vals))]))
  if(!length(vals)) NULL else vals[[1L]]
}

retryable <- function(status) identical(status,429L) || status>=500L

rate_limit_wait_seconds <- function(resp,fallback){
  retry_after <- clean_text(resp_header(resp,"retry-after"))
  if(!is.null(retry_after)){
    sec <- suppressWarnings(as.numeric(retry_after))
    if(!is.na(sec) && sec>=0) return(sec)
    dt <- suppressWarnings(as.POSIXct(retry_after,tz="GMT",format="%a, %d %b %Y %H:%M:%S %Z"))
    if(!is.na(dt)) return(max(0,as.numeric(difftime(dt,Sys.time(),units="secs"))))
  }
  reset <- clean_text(resp_header(resp,"x-ratelimit-reset"))
  if(!is.null(reset)){
    epoch <- suppressWarnings(as.numeric(reset))
    if(!is.na(epoch)) return(max(0,epoch-as.numeric(Sys.time())))
  }
  fallback
}

perform_retry <- function(req,max_attempts=4L){
  errors <- character()
  for(attempt in seq_len(max_attempts)){
    resp <- tryCatch(req_perform(req |> req_error(is_error=function(resp) FALSE) |> req_timeout(25)),error=identity)
    if(!inherits(resp,"error")){
      st <- resp_status(resp)
      if(st<400L || !retryable(st)) return(list(resp=resp,attempts=attempt,errors=errors))
      errors <- c(errors,sprintf("HTTP %d",st))
      if(attempt<max_attempts){
        fallback <- c(1,2,4)[min(attempt,3L)]
        wait <- if(identical(st,429L)) rate_limit_wait_seconds(resp,fallback) else fallback
        if(identical(st,429L) && wait>max_rate_limit_wait){
          stop(sprintf(
            "RATE_LIMIT_EXHAUSTED: HTTP 429 requested %.1f s wait, exceeding configured cap %.1f s",
            wait,max_rate_limit_wait
          ),call.=FALSE)
        }
        Sys.sleep(max(fallback,wait))
      }
    } else {
      errors <- c(errors,conditionMessage(resp))
      if(attempt<max_attempts) Sys.sleep(c(1,2,4)[min(attempt,3L)])
    }
  }
  stop(sprintf("Provider failed after %d attempts: %s",max_attempts,paste(errors,collapse=" | ")),call.=FALSE)
}

epmc_lookup <- function(d){
  req <- request("https://www.ebi.ac.uk/europepmc/webservices/rest/search") |>
    req_url_query(query=sprintf('DOI:"%s"',d),format="json",resultType="core",pageSize=5) |>
    req_headers(Accept="application/json",`User-Agent`="LivestockUmbrellaReview-W02/1.0")
  z <- perform_retry(req)
  st <- resp_status(z$resp)
  if(st>=400L) return(list(status=st,title=NULL,abstract=NULL,author_keywords=character(),returned_doi=NULL,outcome=paste0("http_",st),attempts=z$attempts))
  dat <- resp_body_json(z$resp,simplifyVector=FALSE)
  hits <- dat$resultList$result %||% list()
  exact <- Filter(function(h) identical(norm_doi(h$doi),d),hits)
  if(!length(exact)) return(list(status=st,title=NULL,abstract=NULL,author_keywords=character(),returned_doi=NULL,outcome="no_exact_doi_match",attempts=z$attempts))
  h <- exact[[1L]]
  kws <- clean_keyword_values((h$keywordList %||% list())$keyword %||% NULL)
  list(
    status=st,
    title=clean_text(h$title),
    abstract=clean_abstract(h$abstractText),
    author_keywords=kws,
    returned_doi=norm_doi(h$doi),
    outcome=if(!is.null(clean_abstract(h$abstractText))||!is.null(clean_text(h$title))||length(kws))"exact_doi_metadata_returned" else "exact_doi_no_metadata",
    attempts=z$attempts
  )
}

scopus_extract <- function(obj){
  rr <- obj[["abstracts-retrieval-response"]] %||% obj
  core <- rr[["coredata"]] %||% list()
  title <- clean_text(core[["dc:title"]] %||% core[["title"]])
  doi <- norm_doi(core[["prism:doi"]] %||% core[["doi"]])
  eid <- clean_text(core[["eid"]] %||% rr[["eid"]])
  abstract <- clean_abstract(core[["dc:description"]] %||% core[["description"]])
  if(is.null(abstract)){
    item <- rr[["item"]]
    if(!is.null(item)){
      biblio <- (item[["bibrecord"]] %||% list())[["head"]]
      biblio <- (biblio %||% list())[["abstracts"]]
      if(is.null(biblio)) biblio <- ((item[["bibliography"]] %||% list())[["abstracts"]])
      if(!is.null(biblio)) abstract <- clean_abstract(paste(unlist(biblio,use.names=FALSE),collapse=" "))
    }
  }
  head <- (((rr[["item"]] %||% list())[["bibrecord"]] %||% list())[["head"]] %||% list())
  citation_info <- head[["citation-info"]] %||% list()
  keyword_candidates <- list(
    (rr[["authkeywords"]] %||% list())[["author-keyword"]],
    (rr[["author-keywords"]] %||% list())[["author-keyword"]],
    (head[["author-keywords"]] %||% list())[["author-keyword"]],
    (citation_info[["author-keywords"]] %||% list())[["author-keyword"]]
  )
  author_keywords <- character()
  for(k in keyword_candidates){
    z <- clean_keyword_values(k)
    if(length(z)) author_keywords <- c(author_keywords,z)
  }
  if(length(author_keywords)) author_keywords <- author_keywords[!duplicated(tolower(author_keywords))]
  list(title=title,abstract=abstract,doi=doi,eid=eid,author_keywords=author_keywords)
}

scopus_headers <- function(req) {
  req |>
    req_headers(
      `X-ELS-APIKey`=scopus_key,
      `X-ELS-Insttoken`=scopus_insttoken,
      Accept="application/json"
    ) |>
    req_user_agent("LivestockUmbrellaReview-W02/1.0") |>
    req_error(is_error=function(resp) FALSE)
}

extract_scopus_eid <- function(entry){
  vals <- c(
    clean_text(entry[["eid"]]),
    clean_text(entry[["dc:identifier"]]),
    clean_text(entry[["scopus-id"]]),
    clean_text(entry[["scopus_id"]])
  )
  vals <- vals[!vapply(vals,is.null,logical(1))]
  vals <- trimws(as.character(vals))
  vals <- vals[nzchar(vals)]
  if(!length(vals)) return(NULL)

  normalise_id <- function(x){
    y <- trimws(x)
    y <- sub("^SCOPUS_ID:\\s*","",y,ignore.case=TRUE,perl=TRUE)
    y <- sub("^EID:\\s*","",y,ignore.case=TRUE,perl=TRUE)
    if(grepl("^2-s2\\.0-",y,ignore.case=TRUE)) return(y)
    if(grepl("^[0-9]+$",y)) return(paste0("2-s2.0-",y))
    y
  }

  vals <- unique(vapply(vals,normalise_id,character(1)))
  vals <- vals[nzchar(vals)]
  if(!length(vals)) NULL else vals
}

scopus_search_doi <- function(d){
  req <- request("https://api.elsevier.com/content/search/scopus") |>
    req_url_query(query=sprintf("DOI(%s)",d),count=5,view="STANDARD") |>
    scopus_headers()
  z <- perform_retry(req)
  st <- resp_status(z$resp)
  if(st>=400L) return(list(status=st,entries=list(),outcome=paste0("http_",st),attempts=z$attempts))
  parsed <- tryCatch(resp_body_json(z$resp,simplifyVector=FALSE),error=function(e)NULL)
  if(is.null(parsed)) return(list(status=st,entries=list(),outcome="invalid_json",attempts=z$attempts))
  sr <- parsed[["search-results"]] %||% list()
  total_raw <- sr[["opensearch:totalResults"]] %||% sr[["totalResults"]] %||% "0"
  total <- suppressWarnings(as.integer(as.character(total_raw[[1L]] %||% total_raw)))
  if(is.na(total)) total <- 0L
  entries <- sr[["entry"]] %||% list()

  # Elsevier may return HTTP 200 with an entry-like error/empty object even when
  # totalResults is zero. Treat totalResults as authoritative for presence.
  if(total <= 0L) {
    return(list(status=st,entries=list(),total_results=0L,outcome="no_hits",attempts=z$attempts))
  }

  # Keep only genuine record-like entries. Error-only objects are not Scopus hits.
  if(is.list(entries) && length(entries)) {
    looks_like_record <- function(e) {
      if(!is.list(e)) return(FALSE)
      has_id <- any(c("eid","dc:identifier","scopus-id","scopus_id") %in% names(e))
      has_biblio <- any(c("dc:title","prism:doi","prism:publicationName") %in% names(e))
      !(!is.null(e[["error"]]) && !has_id && !has_biblio) && (has_id || has_biblio)
    }
    entries <- Filter(looks_like_record, entries)
  }

  list(
    status=st,
    entries=entries,
    total_results=total,
    outcome=if(length(entries))"search_hits" else "total_results_without_usable_entry",
    attempts=z$attempts
  )
}

scopus_lookup_eid <- function(eid){
  endpoint <- paste0("https://api.elsevier.com/content/abstract/eid/",URLencode(eid,reserved=TRUE))
  req <- request(endpoint) |>
    req_url_query(view="META_ABS") |>
    scopus_headers()
  z <- perform_retry(req)
  st <- resp_status(z$resp)
  if(st>=400L) return(list(status=st,title=NULL,abstract=NULL,author_keywords=character(),returned_doi=NULL,eid=eid,outcome=paste0("http_",st),attempts=z$attempts))
  parsed <- tryCatch(resp_body_json(z$resp,simplifyVector=FALSE),error=function(e)NULL)
  if(is.null(parsed)) return(list(status=st,title=NULL,abstract=NULL,author_keywords=character(),returned_doi=NULL,eid=eid,outcome="invalid_json",attempts=z$attempts))
  ex <- scopus_extract(parsed)
  list(status=st,title=ex$title,abstract=ex$abstract,author_keywords=ex$author_keywords,returned_doi=ex$doi,eid=ex$eid %||% eid,
       outcome=if(!is.null(ex$title)||!is.null(ex$abstract)||length(ex$author_keywords))"metadata_returned" else "success_no_metadata",
       attempts=z$attempts)
}

scopus_lookup_eid_full <- function(eid){
  endpoint <- paste0("https://api.elsevier.com/content/abstract/eid/",URLencode(eid,reserved=TRUE))
  req <- request(endpoint) |>
    req_url_query(view="FULL") |>
    scopus_headers()
  z <- perform_retry(req)
  st <- resp_status(z$resp)
  if(st>=400L) return(list(status=st,title=NULL,author_keywords=character(),returned_doi=NULL,eid=eid,outcome=paste0("http_",st),attempts=z$attempts,route="retained_eid_full"))
  parsed <- tryCatch(resp_body_json(z$resp,simplifyVector=FALSE),error=function(e)NULL)
  if(is.null(parsed)) return(list(status=st,title=NULL,author_keywords=character(),returned_doi=NULL,eid=eid,outcome="invalid_json",attempts=z$attempts,route="retained_eid_full"))
  ex <- scopus_extract(parsed)
  list(status=st,title=ex$title,author_keywords=ex$author_keywords,returned_doi=ex$doi,eid=ex$eid %||% eid,
       outcome=if(length(ex$author_keywords))"metadata_returned" else "success_no_keywords",
       attempts=z$attempts,route="retained_eid_full")
}

scopus_lookup_doi_full <- function(d){
  endpoint <- paste0("https://api.elsevier.com/content/abstract/doi/",URLencode(d,reserved=TRUE))
  req <- request(endpoint) |>
    req_url_query(view="FULL") |>
    scopus_headers()
  z <- perform_retry(req)
  st <- resp_status(z$resp)
  if(st>=400L) return(list(status=st,title=NULL,author_keywords=character(),returned_doi=NULL,eid=NULL,outcome=paste0("http_",st),attempts=z$attempts,route="direct_doi_full"))
  parsed <- tryCatch(resp_body_json(z$resp,simplifyVector=FALSE),error=function(e)NULL)
  if(is.null(parsed)) return(list(status=st,title=NULL,author_keywords=character(),returned_doi=NULL,eid=NULL,outcome="invalid_json",attempts=z$attempts,route="direct_doi_full"))
  ex <- scopus_extract(parsed)
  list(status=st,title=ex$title,author_keywords=ex$author_keywords,returned_doi=ex$doi,eid=ex$eid,
       outcome=if(length(ex$author_keywords))"metadata_returned" else "success_no_keywords",
       attempts=z$attempts,route="direct_doi_full")
}

scopus_lookup <- function(d){
  endpoint <- paste0("https://api.elsevier.com/content/abstract/doi/",URLencode(d,reserved=TRUE))
  req <- request(endpoint) |>
    req_url_query(view="META_ABS") |>
    scopus_headers()
  z <- perform_retry(req)
  st <- resp_status(z$resp)
  if(st>=400L){
    return(list(status=st,title=NULL,abstract=NULL,author_keywords=character(),returned_doi=NULL,eid=NULL,
                outcome=paste0("http_",st),attempts=z$attempts,route="direct_doi"))
  }
  parsed <- tryCatch(resp_body_json(z$resp,simplifyVector=FALSE),error=function(e)NULL)
  if(is.null(parsed)){
    return(list(status=st,title=NULL,abstract=NULL,author_keywords=character(),returned_doi=NULL,eid=NULL,
                outcome="invalid_json",attempts=z$attempts,route="direct_doi"))
  }
  ex <- scopus_extract(parsed)
  list(
    status=st,title=ex$title,abstract=ex$abstract,author_keywords=ex$author_keywords,
    returned_doi=ex$doi,eid=ex$eid,
    outcome=if(!is.null(ex$title)||!is.null(ex$abstract)||length(ex$author_keywords))"direct_doi_metadata_returned" else "direct_doi_no_metadata",
    attempts=z$attempts,route="direct_doi"
  )
}

read_jsonl <- function(path){
  lines <- readLines(path,warn=FALSE,encoding="UTF-8")
  lines <- lines[nzchar(trimws(lines))]
  lapply(seq_along(lines),function(i)tryCatch(fromJSON(lines[[i]],simplifyVector=FALSE),
    error=function(e)stop(sprintf("Invalid JSON line %d: %s",i,conditionMessage(e)),call.=FALSE)))
}
write_jsonl <- function(xs,path){
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  con <- file(path,"wt",encoding="UTF-8"); on.exit(close(con))
  for(x in xs) writeLines(toJSON(x,auto_unbox=TRUE,null="null",na="null",digits=NA),con,useBytes=TRUE)
}

