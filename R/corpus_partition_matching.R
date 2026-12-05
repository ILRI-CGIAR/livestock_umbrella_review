# Conservative, one-to-one reconciliation; source records are never modified.
canonical_text <- function(x){
  x<-stringi::stri_trans_nfkc(x)
  x<-stringi::stri_trans_general(x,"Any-Latin; Latin-ASCII")
  x<-tolower(x)
  x<-gsub("&amp;","&",x,fixed=TRUE)
  x<-gsub("<[^>]+>","",x)
  gsub("[^a-z0-9]","",x)
}
canonical_doi <- function(x){
  x<-tolower(trimws(x))
  x<-sub("^https?://(dx\\.)?doi\\.org/","",x)
  x<-sub("^doi:\\s*","",x)
  x<-vapply(x,utils::URLdecode,character(1),USE.NAMES=FALSE)
  x<-gsub("[[:space:]]","",x)
  x
}
reconcile <- function(a,b,block){
  av<-function(f)vapply(a,function(x)x[[f]],character(1))
  bv<-function(f)vapply(b,function(x)x[[f]],character(1))
  ah<-av("sha");bh<-bv("sha")
  at<-av("title");bt<-bv("title");an<-canonical_text(at);bn<-canonical_text(bt)
  ad<-canonical_doi(av("doi"));bd<-canonical_doi(bv("doi"))
  ay<-av("year");by<-bv("year")
  author_key<-function(x)paste(sort(canonical_text(x$authors)),collapse="|")
  aa<-vapply(a,author_key,character(1));ba<-vapply(b,author_key,character(1))
  used<-rep(FALSE,length(a));assigned<-rep(NA_integer_,length(b));method<-rep("unresolved_or_ambiguous",length(b))
  candidates<-function(i,stage){
    compatible<-!nzchar(bd[i])|!nzchar(ad)|ad==bd[i]
    same_doi<-nzchar(bd[i])&ad==bd[i]
    same_title<-nzchar(bn[i])&an==bn[i]
    same_year<-grepl("^[0-9]{4}$",by[i])&ay==by[i]
    same_authors<-nzchar(ba[i])&aa==ba[i]
    switch(stage,
      identical_RIS=which(ah==bh[i]),
      exact_DOI_title=which(same_doi&nzchar(bt[i])&at==bt[i]),
      normalised_DOI_title=which(same_doi&same_title),
      exact_title_year_authors=which(compatible&same_title&same_year&same_authors),
      exact_title_year_no_identifiers=which(compatible&nzchar(bt[i])&at==bt[i]&same_year&!nzchar(bd[i])&!nzchar(ad)&!nzchar(ba[i])&!nzchar(aa)),
      unique_DOI_corroborated={
        j<-which(same_doi)
        if(length(j)!=1L)integer() else {
          sim<-if(nzchar(an[j])&&nzchar(bn[i]))1-stringdist::stringdist(an[j],bn[i],method="jw",p=0.1) else 0
          if(sim>=0.95 && (same_year[j]||same_authors[j])) j else integer()
        }
      },
      normalised_title_year_author_variation={
        j<-which(compatible&same_title&same_year)
        if(length(j)!=1L)integer() else {
          # Require a matching first author surname, independently of initials.
          surname<-function(x)if(length(x))canonical_text(sub(",.*$","",x[1])) else ""
          x<-surname(a[[j]]$authors);z<-surname(b[[i]]$authors)
          if(nchar(x)>=3L&&identical(x,z))j else integer()
        }
      }
    )
  }
  stages<-c("identical_RIS","exact_DOI_title","normalised_DOI_title","exact_title_year_authors","unique_DOI_corroborated","normalised_title_year_author_variation","exact_title_year_no_identifiers")
  for(stage in stages){
    pending<-which(is.na(assigned))
    if(!length(pending))break
    proposals<-lapply(pending,function(i)setdiff(candidates(i,stage),which(used)))
    # Resolve only unique candidates not claimed by any other pending exclusion at this stage.
    counts<-table(unlist(proposals,use.names=FALSE))
    for(k in seq_along(pending)){
      ix<-proposals[[k]]
      if(length(ix)==1L && counts[as.character(ix)]==1L){
        i<-pending[k];assigned[i]<-ix;used[ix]<-TRUE;method[i]<-stage
      }
    }
  }
  audit<-data.frame(block=block,exclusion_row=seq_along(b),complete_row=assigned,method=method)
  detail<-list()
  for(i in which(is.na(assigned))){
    sim<-if(nzchar(bn[i]))1-stringdist::stringdist(an,bn[i],method="jw",p=0.1) else rep(0,length(a))
    ix<-unique(c(which(nzchar(bd[i])&ad==bd[i]),which(nzchar(bn[i])&an==bn[i]),head(order(sim,decreasing=TRUE),5)))
    detail[[length(detail)+1L]]<-data.frame(block=block,exclusion_row=i,complete_row=ix,already_matched=used[ix],exclusion_title=bt[i],candidate_title=at[ix],exclusion_doi=bd[i],candidate_doi=ad[ix],exclusion_year=by[i],candidate_year=ay[ix],exclusion_authors=ba[i],candidate_authors=aa[ix],title_similarity=sim[ix])
  }
  list(used=used,audit=audit,detail=if(length(detail))do.call(rbind,detail) else NULL)
}
self_test_partition <- function(){
  rec<-function(t,d="",y="2020",a="Smith, J",h=t)list(title=t,doi=d,year=y,authors=a,sha=h)
  x<-list(rec("Cattle–health: a review","10.1/a"),rec("Pigs and welfare","10.1/b"),rec("Sheep health","","2021","Jones, A"))
  z<-list(rec("cattle health a review","https://doi.org/10.1/a",h="different"),rec("sheep health","","2021","Jones, A",h="different2"))
  m<-reconcile(x,z,1);stopifnot(identical(m$audit$complete_row,c(1L,3L)),sum(m$used)==2)
  conflict<-reconcile(x,list(rec("Pigs and welfare","10.1/wrong",h="different")),1)
  stopifnot(is.na(conflict$audit$complete_row))
  ambiguous<-reconcile(c(x,list(x[[1]])),list(z[[1]]),1);stopifnot(is.na(ambiguous$audit$complete_row))
  collision<-reconcile(x,list(z[[1]],z[[1]]),1);stopifnot(all(is.na(collision$audit$complete_row)))
  no_ids<-list(rec("Same title","","2020",character(),h="a"),rec("Same title","","2021",character(),h="b"),rec("Other title","","2020",character(),h="c"))
  ex<-list(rec("Same title","","2021",character(),h="d"),rec("Same title","","2020",character(),h="e"),rec("Other title","","2020",character(),h="f"))
  stopifnot(identical(reconcile(no_ids,ex,1)$audit$complete_row,c(2L,1L,3L)))
  stopifnot(is.na(reconcile(c(no_ids,list(no_ids[[1]])),list(ex[[2]]),1)$audit$complete_row))
  cat("PASS: synthetic reconciliation tests (formatting, conflicting DOI, ambiguous and competing matches)\n")
}
