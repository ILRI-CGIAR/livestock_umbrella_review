# Generate the response schema from the canonical CSV; no independently edited JSON schema.
library(jsonlite)
build_w07_schema <- function(path) {
 d <- read.csv(path,stringsAsFactors=FALSE,check.names=FALSE)
 stopifnot(nrow(d)==(if ("REGIONS (see separate country list)" %in% d$field) 23L else 22L),!anyDuplicated(d$field),all(d$type %in% c("single","multi","text","year","integer")))
 str <- function() list(type="string")
 enum <- function(x) list(type="string",enum=as.list(x))
 arr <- function(x) list(type="array",items=x)
 obj <- function(x) list(type="object",properties=x,required=as.list(names(x)),additionalProperties=FALSE)
 loc <- obj(list(document=str(),page=list(anyOf=list(list(type="integer"),enum("NR"))),section_or_table=str(),quotation=str()))
 fields <- list()
 for(i in seq_len(nrow(d))) {
  f <- d$field[i]; t <- d$type[i]; a <- fromJSON(d$allowed_values_json[i]); binary <- d$missing_value[i]=="No"
  v <- switch(t,single=enum(c(a,if(!binary)"NR")),multi=list(anyOf=list(arr(enum(a)),enum("NR"))),text=str(),year=list(type="string",pattern="^(?:[0-9]{4}|NR)$"),integer=list(anyOf=list(list(type="integer",minimum=0L),enum("NR"))))
  code <- if(length(a)) enum(a) else str()
  x <- list(value=v,evidence=arr(obj(list(code=code,locations=arr(loc)))),note=str())
  if(f=="Source Type") x$other_specification <- str()
  if(f=="LIVESTOCK ANIMALS") {
   x$other_specification <- arr(str())
   x$species_evidence <- arr(obj(list(species=str(),code=enum(setdiff(a,"not reported")),locations=arr(loc))))
  }
  fields[[f]] <- obj(x)
 }
 obj(list(extraction=obj(fields),supplementary_materials_status=enum(c("available and examined","none identified","identified but unavailable","NR")),extraction_note=str()))
}
