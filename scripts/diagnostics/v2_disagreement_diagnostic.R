library(jsonlite)
dir.create("diagnostics",showWarnings=FALSE)
x<-read.csv("recovered/decisions.csv",stringsAsFactors=FALSE)
p<-read.csv("recovered/paired_fixed_comparison.csv",stringsAsFactors=FALSE)
stopifnot(nrow(x)==1000L,!anyDuplicated(x$record_id),!anyNA(x$llm_decision),sum(x$set=="fixed")==500L,sum(x$set=="rotating_1")==500L,nrow(p)==500L,!anyDuplicated(p$record_id))
z<-x[x$human_decision!=x$llm_decision,]
stopifnot(nrow(z)==102L,sum(z$human_decision=="include")==57L,sum(z$human_decision=="exclude")==45L)
z$previous<-p$v1[match(z$record_id,p$record_id)]
z$disagreement_type<-ifelse(z$set=="rotating_1","new_sample",ifelse(z$previous==z$llm_decision,"persistent","introduced"))
stopifnot(sum(z$disagreement_type=="persistent")==30L,sum(z$disagreement_type=="introduced")==14L)
rows<-lapply(readLines("recovered/screening_results.jsonl",warn=FALSE,encoding="UTF-8"),fromJSON,simplifyVector=FALSE)
ids<-vapply(rows,function(q)q$record_id,character(1))
stopifnot(!anyDuplicated(ids),setequal(ids,x$record_id))
# Do not expose any original record text, IDs, or unredacted justifications in public logs.
# Classify existing justifications using deterministic lexical indicators only.
# Multiple categories may apply; these are indicators, not verified eligibility judgments.
patterns<-c(
 methods="systematic (search|method|evidence|review|synthesis)|narrative|review methods|meta.analysis|study design|searching|evidence.gathering|secondary research|primary (research|study|data|experiment)|synthesis design",
 livestock="livestock (connection|component|system|specific|related)|terrestrial livestock|animal.source|livestock evidence|livestock products|livestock relevance|animal population|livestock commodity",
 outcomes="outcome domain|eligible outcome|nutrition|food security|livelihood|productivity|production performance|soil|biodiversity|environmental|one health|disease|health",
 geography="geograph|eligible countr|lmic|high.income|country|countries|region",
 primary="primary (research|study|data|experiment|empirical)|genomic validation|individual (study|experiment)|original data",
 equine="equin|horse|donkey|mule",
 laboratory="in vitro|laboratory|embryo|cell culture",
 editorial="editorial|commentary|opinion|perspective|protocol without",
 diet="diet|nutrition|food consumption|meat|dairy|protein|milk",
 one_health="zoon|pathogen|antimicrobial|infection|disease|health|vector",
 environmental="soil|manure|grazing|pasture|carbon|climate|biodiversity|environment|water",
 mixed_scope="broader|multiple|distinguish|separat|incidental|not specific|not explicit|unspecified|not reported|not indicate|does not establish")
for(n in names(patterns)) z[[n]]<-FALSE
for(i in seq_len(nrow(z))){
 q<-rows[[match(z$record_id[i],ids)]]
 v<-Filter(function(a)!isTRUE(a$technical_failure)&&identical(a$decision,z$llm_decision[i]),q$votes)
 stopifnot(length(v)>=2L)
 t<-paste(vapply(v,function(a)a$justification,character(1)),collapse=" | ")
 for(n in names(patterns))z[[n]][i]<-grepl(patterns[[n]],t,ignore.case=TRUE,perl=TRUE)
}
# More useful criterion-level coding for exclusions, based on negative clauses only.
# This is an auditable heuristic, not another LLM classification.
ex_patterns<-c(
 insufficient_methods="(no|not|without|lack|unclear|insufficient|doesn.t|cannot|fails to).{0,65}(systematic|synthesis|review design|search method|evidence.gathering)|narrative review|meta.analysis.{0,50}(alone|not sufficient|not establish)",
 no_livestock_link="(no|not|without|lack|unclear|doesn.t|cannot).{0,65}(livestock|terrestrial|animal.source|farm animal)|incidental|unrelated to livestock",
 no_eligible_outcome="(no|not|without|lack|unclear|doesn.t|cannot).{0,65}(eligible outcome|outcome domain|eligible .* outcome)",
 geographic_exclusion="(restricted|exclusively|only|limited).{0,50}(high.income|countries|country|region)|geograph.{0,50}(ineligible|not eligible|not met)",
 clear_primary=patterns[["primary"]],
 equine=patterns[["equine"]],
 laboratory=patterns[["laboratory"]],
 editorial=patterns[["editorial"]])
for(n in names(ex_patterns))z[[paste0("ex_",n)]]<-z$llm_decision=="exclude"&grepl(ex_patterns[[n]],z$justification,ignore.case=TRUE,perl=TRUE)
write.csv(z,"diagnostics_private.csv",row.names=FALSE)
# Aggregate only in public logs. Restricted case-level explanations remain encrypted.
cat("VERIFIED disagreements:",nrow(z),"\n")
print(with(z,table(set,human_decision,disagreement_type)))
for(s in c("fixed","rotating_1"))for(d in c("include","exclude")){
 a<-z[z$set==s&z$human_decision==d,]
 cat("GROUP",s,"human",d,"n",nrow(a),"\n")
 for(n in names(patterns))cat("INDICATOR",n,sum(a[[n]]),"\n")
 if(d=="include")for(n in names(ex_patterns))cat("EXCLUSION_INDICATOR",n,sum(a[[paste0("ex_",n)]]),"\n")
}
ledger<-fromJSON("archived/cost_ledger.json")
stopifnot(ledger$requests==2036L,is.finite(ledger$estimated_cost_upper_usd),is.finite(ledger$cached_fraction_all_input))
cat("LEDGER\n");print(ledger)
for(f in c("performance_ci.csv","paired_delta_ci.csv")){cat("REPORT",f,"\n");print(read.csv(file.path("archived",f)))}
