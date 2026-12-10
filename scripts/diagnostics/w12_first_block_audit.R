library(httr2)
library(jsonlite)
library(digest)
library(readxl)
dir.create("diagnostics",showWarnings=FALSE)
dir.create("restricted",showWarnings=FALSE)
token<-Sys.getenv("ZENODO_ACCESS_TOKEN")
stopifnot(nzchar(token))
zreq<-function(url){stopifnot(grepl("^https://zenodo\\.org/api/",url));request(url)|>req_auth_bearer_token(token)|>req_retry(max_tries=3)|>req_timeout(180)}
id<-25060956
base<-paste0("https://zenodo.org/api/deposit/depositions/",id)
d<-req_perform(zreq(base))|>resp_body_json(simplifyVector=FALSE)
f<-d$files
if(!length(f))f<-req_perform(zreq(paste0(base,"/files")))|>resp_body_json(simplifyVector=FALSE)
stopifnot(length(f)>0)
nm<-vapply(f,function(x)if(is.null(x$filename))x$key else x$filename,character(1))
stopifnot(!anyDuplicated(nm),all(basename(nm)==nm))
write.csv(data.frame(file=nm), "restricted/file_names.csv",row.names=FALSE)
cat("Deposit accessible; files:",length(f),"\n")
norm<-function(x)tolower(trimws(as.character(x)))
audit<-function(df,source){
 cat("Table",source,":",nrow(df),"rows;",ncol(df),"columns\n")
 # Only report aggregate counts and column headings, never titles, DOIs or other record-level data.
 cn<-names(df);cat("Columns:",paste(cn,collapse=" | "),"\n")
 candidates<-grep("decision|exclu|inclu|reason|outcome|language|context|status|screen|eligib",cn,ignore.case=TRUE)
 for(j in candidates){
  v<-norm(df[[j]]);v[is.na(v)|!nzchar(v)]<-"[missing]"
  t<-sort(table(v),decreasing=TRUE)
  if(length(t)<=25L&&all(nchar(names(t))<=100L)){
   # Only expose recognised categorical labels; other values stay restricted.
   write.csv(as.data.frame(t),file.path("restricted",paste0(source,"_column_",j,"_counts.csv")),row.names=FALSE)
   cat("Candidate column",j,cn[j],": distinct",length(t),"; missing",sum(v=="[missing]"),"\n")
   if(all(grepl("^(include[d]?|exclude[d]?|yes|no|true|false|0|1|[1-4]|\\[missing\\]|wrong[ _].*|mixed[ /_].*|unknown|english|french|spanish|not retrieved|not found|uncertain|eligible|ineligible|awaiting.*|full text.*|protocol.*|food security.*|livelihood.*|one health.*|sustainable natural.*)$",names(t),ignore.case=TRUE)))print(t)
  }else cat("Candidate column",j,cn[j],": distinct",length(t),"; missing",sum(v=="[missing]"),"\n")
 }
 for(j in grep("doi|title|record.?id|pdf|file.?name",cn,ignore.case=TRUE)){
  v<-norm(df[[j]]);ok<-!is.na(v)&nzchar(v);cat("Linking column",cn[j],": present",sum(ok),"; duplicated nonmissing",sum(duplicated(v[ok])),"\n")
 }
 write.csv(df,file.path("restricted",paste0(source,".csv")),row.names=FALSE)
}
for(i in seq_along(f)){
 ext<-tolower(tools::file_ext(nm[i]))
 cat("File",i,"extension:",ext,"\n")
 if(!ext %in% c("csv","tsv","xlsx","xls","ris"))next
 p<-file.path("restricted",paste0("source_",i,".",ext))
 url<-f[[i]]$links$download;if(is.null(url))url<-f[[i]]$links$content
 req_perform(zreq(url),path=p)
 checksum<-f[[i]]$checksum
 if(!is.null(checksum)){stopifnot(identical(sub("^md5:","",checksum),unname(tools::md5sum(p))))}
 if(ext %in% c("xlsx","xls")){
  sheets<-excel_sheets(p)
  for(j in seq_along(sheets))audit(as.data.frame(read_excel(p,sheet=j,.name_repair="unique")),paste0("file",i,"_sheet",j))
 }else if(ext %in% c("csv","tsv")){
  audit(read.delim(p,sep=if(ext=="csv")"," else "\t",check.names=FALSE,stringsAsFactors=FALSE),paste0("file",i))
 }else{
  x<-readLines(p,warn=FALSE);cat("RIS records:",sum(grepl("^TY  -",x)),"; DOI tags:",sum(grepl("^DO  -",x)),"\n")
  tags<-sub("  -.*$","",grep("^[A-Z0-9]{2}  -",x,value=TRUE));print(sort(table(tags),decreasing=TRUE))
 }
}
cat("Audit complete; no model requests, no sample allocation.\n")
