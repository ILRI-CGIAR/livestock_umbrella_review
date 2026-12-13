library(jsonlite)
library(digest)
refpath <- "validation/w07_reference_30.json"
stopifnot(system2("git",c("hash-object",refpath),stdout=TRUE)=="4ff83f8d9815eeaed8af0c505d46a788826f01a8")
ref <- fromJSON(refpath,simplifyVector=FALSE)$records
stopifnot(length(ref)==30L)
schema <- read.csv("prompts/W07_extraction_schema_V3_2.csv",stringsAsFactors=FALSE)
mp <- read.csv("user_input/w07_country_region_mapping.csv",stringsAsFactors=FALSE)
mapping <- setNames(mp$region,mp$iso3)
region <- "REGIONS (see separate country list)"
country <- "Countries (where stated)"
objective <- "Author-stated objective of review"
norm <- function(x,f){
 v <- sort(unique(as.character(unlist(x,use.names=FALSE))))
 if(schema$type[match(f,schema$field)]=="multi" && schema$mandatory[match(f,schema$field)]=="false")v <- setdiff(v,"NR")
 v
}
for(d in c("initial","verified")){
 l <- read.csv(file.path(d,"cost_ledger.csv")); stopifnot(nrow(l)==30L,all(l$status=="completed"),!anyDuplicated(l$pilot_id))
}
a <- read.csv("initial/verified_manifest.csv"); b <- read.csv("verified/verified_manifest.csv"); b <- b[match(a$pilot_id,b$pilot_id),]; stopifnot(identical(a$sha256,b$sha256))
a <- read.csv("initial/preflight.csv"); b <- read.csv("verified/preflight.csv"); b <- b[match(a$pilot_id,b$pilot_id),]; stopifnot(identical(a$image_pages,b$image_pages))
rows <- data.frame()
for(rec in ref){
 id <- rec$id
 for(arm in c("initial","verified")){
  e <- fromJSON(file.path(paste0(arm,"_private"),paste0("poppler_",id,"_extraction.json")),simplifyVector=FALSE)$extraction
  stopifnot(setequal(names(e),schema$field))
  for(f in names(rec$fields)){
   if(is.null(rec$fields[[f]])||f==objective)next
   h <- norm(rec$fields[[f]],f); m <- norm(e[[f]]$value,f)
   if(f==region){
    cc <- norm(e[[country]]$value,country)
    if(length(cc)&&all(cc%in%names(mapping)))m <- norm(unname(mapping[cc]),region)
   }
   rows <- rbind(rows,data.frame(id=id,sample=rec$sample,arm=arm,field=f,tp=length(intersect(h,m)),fp=length(setdiff(m,h)),fn=length(setdiff(h,m)),exact=as.integer(setequal(h,m)),reference=toJSON(h),model=toJSON(m)))
  }
 }
}
summ <- function(z){
 tp <- sum(z$tp); fp <- sum(z$fp); fn <- sum(z$fn)
 list(n=nrow(z),tp=tp,fp=fp,fn=fn,exact=sum(z$exact),precision=tp/(tp+fp),recall=tp/(tp+fn),f1=2*tp/(2*tp+fp+fn))
}
emit <- function(tag,obj)cat(tag," ",toJSON(obj,auto_unbox=TRUE,na="null"),"\n",sep="")
dir.create("comparison")
x <- rows[rows$arm=="initial",]; y <- rows[rows$arm=="verified",]
stopifnot(nrow(x)==610L,identical(x$id,y$id),identical(x$field,y$field))
for(arm in c("initial","verified")){
 z <- rows[rows$arm==arm,]
 emit("OVERALL",c(list(arm=arm),summ(z)))
 art <- lapply(split(z,z$id),summ)
 emit("ARTICLE_SUMMARY",list(arm=arm,macro_f1=mean(sapply(art,function(v)v$f1)),perfect=sum(sapply(art,function(v)v$exact==v$n))))
 for(id in names(art))emit("ARTICLE",c(list(arm=arm,id=id),art[[id]]))
 for(sample in unique(z$sample)){ q <- z[z$sample==sample,]; a <- lapply(split(q,q$id),summ); emit("SAMPLE",c(list(arm=arm,sample=sample,macro_f1=mean(sapply(a,function(v)v$f1)),perfect=sum(sapply(a,function(v)v$exact==v$n))),summ(q))) }
 for(f in unique(z$field))emit("FIELD",c(list(arm=arm,field=f),summ(z[z$field==f,])))
}
emit("TRANSITION",list(corrected=sum(x$exact==0&y$exact==1),regressed=sum(x$exact==1&y$exact==0),incorrect_both=sum(x$exact==0&y$exact==0),correct_both=sum(x$exact==1&y$exact==1),changed=sum(x$model!=y$model)))
for(i in which(x$model!=y$model))emit("CHANGE",list(id=x$id[i],field=x$field[i],reference=fromJSON(x$reference[i]),initial=fromJSON(x$model[i]),verified=fromJSON(y$model[i])))
write.csv(rows,"comparison/categorical_comparison.csv",row.names=FALSE)
