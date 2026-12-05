x <- read.csv("private/unresolved_match_candidates.csv",stringsAsFactors=FALSE,na.strings=NULL)
stopifnot(all(c("block","exclusion_row","complete_row","already_matched","exclusion_title","candidate_title","exclusion_doi","candidate_doi","exclusion_year","candidate_year","exclusion_authors","candidate_authors","title_similarity") %in% names(x)))
has <- function(s) !is.na(s)&nzchar(s)
norm <- function(s)gsub("[^a-z0-9]","",tolower(s))
eq <- function(a,b)has(a)&has(b)&a==b
x$doi_agrees <- eq(x$exclusion_doi,x$candidate_doi)
x$doi_conflicts <- has(x$exclusion_doi)&has(x$candidate_doi)&!x$doi_agrees
x$title_agrees <- eq(norm(x$exclusion_title),norm(x$candidate_title))
x$year_agrees <- eq(x$exclusion_year,x$candidate_year)
x$authors_agree <- eq(x$exclusion_authors,x$candidate_authors)
x$title_contains <- mapply(function(a,b)has(a)&&has(b)&&(grepl(a,b,fixed=TRUE)||grepl(b,a,fixed=TRUE)),norm(x$exclusion_title),norm(x$candidate_title))
x$exclusion_title_length <- nchar(x$exclusion_title)
x$candidate_title_length <- nchar(x$candidate_title)
x$exclusion_has_doi <- has(x$exclusion_doi)
x$candidate_has_doi <- has(x$candidate_doi)
x$exclusion_has_authors <- has(x$exclusion_authors)
x$candidate_has_authors <- has(x$candidate_authors)
x$exclusion_has_year <- has(x$exclusion_year)
x$candidate_has_year <- has(x$candidate_year)
fields <- c("block","exclusion_row","complete_row","already_matched","title_similarity","doi_agrees","doi_conflicts","title_agrees","title_contains","year_agrees","authors_agree","exclusion_title_length","candidate_title_length","exclusion_has_doi","candidate_has_doi","exclusion_has_authors","candidate_has_authors","exclusion_has_year","candidate_has_year")
out <- x[,fields]
# Anonymised diagnostic output: no title, abstract, author, DOI or publication metadata values.
stopifnot(length(unique(paste(out$block,out$exclusion_row)))==30L)
write.csv(out,"diagnostics/candidate_evidence.csv",row.names=FALSE)
for(k in unique(paste(out$block,out$exclusion_row))){
 z<-out[paste(out$block,out$exclusion_row)==k,]
 z<-z[order(!z$doi_agrees,!z$title_agrees,-z$title_similarity),]
 cat("Unresolved block/row",k,"\n")
 print(z,row.names=FALSE)
}
cat("PASS: analysed all 30 unresolved exclusions; no matching decisions changed.\n")
