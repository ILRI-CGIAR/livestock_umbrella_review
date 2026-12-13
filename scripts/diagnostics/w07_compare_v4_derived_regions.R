library(jsonlite)
library(digest)
source("scripts/diagnostics/w07_derive_regions.R")
dir.create("derived_validation",showWarnings=FALSE)
base_path <- "validation/w07_v3_2/reference_final.csv"
ref <- read.csv(base_path,stringsAsFactors=FALSE,check.names=FALSE)
stopifnot(nrow(ref)==230L,!anyDuplicated(paste(ref$pilot_id,ref$field)))
# Verify immutable Git blob hash, rather than silently accept an edited reference.
bytes <- readBin(base_path,"raw",n=file.size(base_path))
header <- c(charToRaw(paste0("blob ",length(bytes))),as.raw(0))
stopifnot(digest(c(header,bytes),algo="sha1",serialize=FALSE)=="747f0704329762df8298282f17a395e4861fb478")
model <- fromJSON("audit/poppler/coded_values_deidentified.json",simplifyVector=FALSE)
stopifnot(length(model$records)==10L,length(model$fields)==23L)
fields <- unlist(model$fields)
country <- "Countries (where stated)"
region <- "REGIONS (see separate country list)"
get_codes <- function(x) {
 x <- as.character(unlist(x,use.names=FALSE))
 unique(x[!is.na(x) & nzchar(x) & x!="NR"])
}
rr <- lapply(model$records,function(x){
 h <- ref[ref$pilot_id==x$pilot_id & ref$field==country,]
 stopifnot(nrow(h)==1L)
 hc <- get_codes(fromJSON(h$final_human_json))
 mc <- get_codes(x$codes[[match(country,fields)]])
 hr <- w07_derive_regions(hc); mr <- w07_derive_regions(mc)
 data.frame(pilot_id=x$pilot_id,human_countries=paste(sort(hc),collapse=";"),
  model_countries=paste(sort(mc),collapse=";"),
  human_derived_regions=paste(hr,collapse=";"),model_derived_regions=paste(mr,collapse=";"),
  exact=setequal(hr,mr),country_reference_status=h$status,stringsAsFactors=FALSE)
})
write.csv(do.call(rbind,rr),"derived_validation/regions.csv",row.names=FALSE)
cat("W07_DERIVED_REGIONS ",toJSON(do.call(rbind,rr),dataframe="rows",auto_unbox=TRUE),"\n",sep="")
