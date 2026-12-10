library(httr2)
token<-Sys.getenv("ZENODO_ACCESS_TOKEN")
stopifnot(nzchar(token))
p<-"private_sample/v8_validation_false_negatives_sample50.csv"
stopifnot(file.exists(p),file.info(p)$size>0)
zreq<-function(url){stopifnot(grepl("^https://zenodo\\.org/api/",url));request(url)|>req_auth_bearer_token(token)|>req_timeout(180)}
# Create an unpublished draft in the project's existing restricted Zenodo account.
draft<-req_perform(zreq("https://zenodo.org/api/deposit/depositions")|>req_method("POST")|>req_body_json(list(metadata=list(title="Livestock umbrella review: V8 independent validation false-negative sample (50 records)",upload_type="dataset",description="Restricted working adjudication sample; unpublished draft. Original human and model decisions retained.",access_right="restricted",creators=list(list(name="ILRI Livestock Umbrella Review"))))))|>resp_body_json(simplifyVector=FALSE)
stopifnot(length(draft$id)==1L,identical(draft$metadata$access_right,"restricted"),!isTRUE(draft$submitted))
cat("Unpublished restricted draft ID:",draft$id,"\n")
url<-paste0(draft$links$bucket,"/",basename(p))
r<-req_perform(zreq(url)|>req_method("PUT")|>req_body_file(p))
stopifnot(resp_status(r)%in%c(200L,201L))
remote<-resp_body_json(r,simplifyVector=FALSE)
stopifnot(isTRUE(as.numeric(remote$size)==file.info(p)$size),identical(tolower(remote$checksum),paste0("md5:",unname(tools::md5sum(p)))))
cat("PASS: sample CSV uploaded and checksum verified; draft NOT published.\n")
cat("Draft page: https://zenodo.org/uploads/",draft$id,"\n",sep="")
