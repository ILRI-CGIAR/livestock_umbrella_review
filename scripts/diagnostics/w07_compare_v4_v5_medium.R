library(jsonlite)
library(digest)
refpath <- "validation/w07_reference_30.json"
stopifnot(system2("git",c("hash-object",refpath),stdout=TRUE)=="4ff83f8d9815eeaed8af0c505d46a788826f01a8")
ref <- fromJSON(refpath,simplifyVector=FALSE)$records
stopifnot(length(ref)==30L)
ids <- vapply(ref,function(x)x$id,character(1))
stopifnot(!anyDuplicated(ids))
schema <- read.csv("prompts/W07_extraction_schema_V3_2.csv",stringsAsFactors=FALSE)
mp <- read.csv("user_input/w07_country_region_mapping.csv",stringsAsFactors=FALSE)
mapping <- setNames(mp$region,mp$iso3)
region <- "REGIONS (see separate country list)"
country <- "Countries (where stated)"
objective <- "Author-stated objective of review"
norm <- function(x,field) {
 v <- sort(unique(as.character(unlist(x,use.names=FALSE))))
 if(schema$type[match(field,schema$field)]=="multi" && schema$mandatory[match(field,schema$field)]=="false") v <- setdiff(v,"NR")
 v
}
# Free text exact matching is reported separately from categorical scores.
# Normalised edit similarity is descriptive, not a semantic equivalence judgement.
textnorm <- function(x) trimws(gsub("[[:space:]]+"," ",tolower(gsub("[[:punct:]]"," ",x))))
sim <- function(a,b){
 a <- textnorm(a); b <- textnorm(b)
 if(!length(a)||!length(b))return(0)
 if(max(nchar(a),nchar(b))==0)return(1)
 1-as.numeric(adist(a,b))/max(nchar(a),nchar(b))
}
arms <- c("v4dev","v4mid","v4last","v5dev","v5mid","v5last")
vals <- list(v4=list(),v5=list()); usage <- data.frame(); rows <- data.frame(); audit <- data.frame()
for(arm in arms){
 version <- substr(arm,1,2)
 cfg <- fromJSON(file.path(arm,"config.json"))
 stopifnot(cfg$reasoning_effort=="medium",cfg$model=="gpt-6-luna")
 promptpath <- paste0("prompts/W07_extraction_prompt_",toupper(version),".txt")
 stopifnot(cfg$prompt_sha256==digest(promptpath,algo="sha256",file=TRUE,serialize=FALSE),cfg$schema_csv_sha256==digest("prompts/W07_extraction_schema_V3_2.csv",algo="sha256",file=TRUE,serialize=FALSE))
 ledger <- read.csv(file.path(arm,"cost_ledger.csv"),stringsAsFactors=FALSE)
 manifest <- read.csv(file.path(arm,"verified_manifest.csv"),stringsAsFactors=FALSE)
 pre <- read.csv(file.path(arm,"preflight.csv"),stringsAsFactors=FALSE)
 stopifnot(nrow(ledger)==10L,all(ledger$status=="completed"),!anyDuplicated(ledger$pilot_id))
 for(i in seq_len(nrow(ledger))){
  id <- ledger$pilot_id[i]; ri <- match(id,ids); stopifnot(!is.na(ri),is.null(vals[[version]][[id]]))
  mi <- match(id,manifest$pilot_id); pi <- match(id,pre$pilot_id)
  stopifnot(!is.na(mi),!is.na(pi),tolower(manifest$doi[mi])==tolower(ref[[ri]]$doi))
  tag <- paste0("poppler_",id)
  b <- fromJSON(file.path(paste0("private_",arm),paste0(tag,"_raw.json")),simplifyVector=FALSE)
  e <- fromJSON(file.path(paste0("private_",arm),paste0(tag,"_extraction.json")),simplifyVector=FALSE)
  stopifnot(b$status=="completed",setequal(names(e$extraction),schema$field))
  vals[[version]][[id]] <- lapply(e$extraction,function(x)x$value)
  usage <- rbind(usage,data.frame(version=version,id=id,sample=ref[[ri]]$sample,input=b$usage$input_tokens,output=b$usage$output_tokens,reasoning=b$usage$output_tokens_details$reasoning_tokens,cost=ledger$cost_upper_usd[i],links=ledger$link_validation[i],model=b$model,sha256=manifest$sha256[mi],image_pages=as.character(pre$image_pages[pi]),cap=pre$max_output_tokens[pi],parser=cfg$poppler_version,response_schema=cfg$response_schema_sha256))
 }
}
stopifnot(all(vapply(vals,length,integer(1))==30L))
a <- usage[usage$version=="v4",]; b <- usage[usage$version=="v5",]; b <- b[match(a$id,b$id),]
for(k in c("id","sha256","image_pages","cap","parser","response_schema"))stopifnot(identical(a[[k]],b[[k]]))
for(rec in ref){
 h <- rec$fields
 if(!is.null(h[[country]])&&length(norm(h[[country]],country))&&all(norm(h[[country]],country)%in%names(mapping))){
  mapped <- unique(unname(mapping[norm(h[[country]],country)]))
  if(!all(mapped%in%norm(h[[region]],region)))audit <- rbind(audit,data.frame(id=rec$id,issue="reference country-region mismatch"))
 }
 for(f in names(h)){
  if(is.null(h[[f]]))next
  hv <- norm(h[[f]],f)
  for(v in names(vals)){
   mv <- norm(vals[[v]][[rec$id]][[f]],f)
   for(mode in c("raw","country_first")){
    mm <- mv
    if(mode=="country_first"&&f==region){
     cc <- norm(vals[[v]][[rec$id]][[country]],country)
     if(length(cc)&&all(cc%in%names(mapping)))mm <- norm(unname(mapping[cc]),region)
    }
    rows <- rbind(rows,data.frame(version=v,id=rec$id,sample=rec$sample,field=f,mode=mode,type=schema$type[match(f,schema$field)],tp=length(intersect(hv,mm)),fp=length(setdiff(mm,hv)),fn=length(setdiff(hv,mm)),exact=as.integer(setequal(hv,mm)),similarity=if(f==objective)sim(hv,mm) else NA_real_,reference=toJSON(hv),model=toJSON(mm)))
   }
  }
 }
}
stopifnot(nrow(rows)==630L*4L)
dir.create("comparison")
# Objective free text excluded from categorical micro-F1 and reported separately.
summ <- function(z){
 tp <- sum(z$tp); fp <- sum(z$fp); fn <- sum(z$fn)
 list(n=nrow(z),tp=tp,fp=fp,fn=fn,exact=sum(z$exact),precision=if(tp+fp)tp/(tp+fp) else NA,recall=if(tp+fn)tp/(tp+fn) else NA,f1=if(2*tp+fp+fn)2*tp/(2*tp+fp+fn) else NA)
}
emit <- function(tag,obj)cat(tag," ",toJSON(obj,auto_unbox=TRUE,na="null"),"\n",sep="")
for(v in names(vals)){
 for(mode in c("raw","country_first")){
  z <- rows[rows$version==v&rows$mode==mode,]
  emit("OVERALL",c(list(version=v,mode=mode),summ(z[z$field!=objective,])))
  emit("ALL_EXACT",list(version=v,mode=mode,n=nrow(z),exact=sum(z$exact)))
  if(mode=="country_first"){
   for(s in unique(z$sample))emit("SAMPLE",c(list(version=v,sample=s),summ(z[z$sample==s&z$field!=objective,])))
   for(f in unique(z$field)){
    q <- z[z$field==f,]
    emit("FIELD",c(list(version=v,field=f),summ(q),if(f==objective)list(mean_similarity=mean(q$similarity))else list()))
   }
   emit("USAGE",list(version=v,input=sum(usage$input[usage$version==v]),output=sum(usage$output[usage$version==v]),reasoning=sum(usage$reasoning[usage$version==v]),cost=sum(usage$cost[usage$version==v]),link_pass=sum(usage$version==v&usage$links=="pass")))
  }
 }
}
z <- rows[rows$mode=="country_first"&rows$field!=objective,]
x <- z[z$version=="v4",]; y <- z[z$version=="v5",]; stopifnot(identical(x$id,y$id),identical(x$field,y$field))
emit("TRANSITION",list(n=nrow(x),correct_both=sum(x$exact==1&y$exact==1),corrected=sum(x$exact==0&y$exact==1),regressed=sum(x$exact==1&y$exact==0),incorrect_both=sum(x$exact==0&y$exact==0)))
for(f in unique(x$field)){
 i <- x$field==f
 emit("FIELD_TRANSITION",list(field=f,corrected=sum(i&x$exact==0&y$exact==1),regressed=sum(i&x$exact==1&y$exact==0),incorrect_both=sum(i&x$exact==0&y$exact==0)))
}
# Public logs and artifact contain codes only, never PDF text or extracted objectives.
safe <- rows[rows$field!=objective,]
write.csv(safe,"comparison/categorical_comparison.csv",row.names=FALSE)
write.csv(rows[rows$field==objective,setdiff(names(rows),c("reference","model"))],"comparison/objective_text_similarity.csv",row.names=FALSE)
write.csv(usage,"comparison/usage.csv",row.names=FALSE)
write.csv(audit,"comparison/reference_audit.csv",row.names=FALSE)
emit("REFERENCE_AUDIT",list(country_region_mismatches=nrow(audit),ids=if(nrow(audit))audit$id else character()))
for(i in which(x$exact==0|y$exact==0))emit("CONFLICT",list(id=x$id[i],field=x$field[i],reference=fromJSON(x$reference[i]),v4=fromJSON(x$model[i]),v5=fromJSON(y$model[i])))
