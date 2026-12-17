#!/usr/bin/env Rscript
# Execute from any working directory; copying this directory is sufficient.
script<-sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1])
root<-dirname(normalizePath(script,mustWork=TRUE))
for(f in c("core.R","providers.R","retrieve.R"))source(file.path(root,"R",f))
args<-commandArgs(TRUE)
arg<-function(flag,default=NULL){i<-match(flag,args);if(is.na(i))return(default);if(i==length(args))stop(paste("Missing value",flag));args[[i+1L]]}
input<-arg("--input"); doi<-arg("--doi");out<-arg("--output","supplementary-output")
if(is.null(input)==is.null(doi))stop("Supply exactly one of --input (CSV column doi or newline text) and --doi")
if(!is.null(input)){
 if(grepl("\\.csv$",input,ignore.case=TRUE)){
  x<-read.csv(input,check.names=FALSE,stringsAsFactors=FALSE);i<-match("doi",tolower(names(x)));if(is.na(i))stop("CSV needs a DOI column");doi<-x[[i]]
 }else doi<-readLines(input,warn=FALSE)
}
cfg<-supp_config(timeout=as.numeric(arg("--timeout","25")),retries=as.integer(arg("--retries","2")),
 pdf_dir=arg("--pdf-dir"))
summary<-supp_batch(doi,out,cfg,retry="--retry"%in%args,workers=as.integer(arg("--workers","1")))
if(summary$pending>0L)stop("Incomplete run")
