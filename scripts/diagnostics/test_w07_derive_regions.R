source("scripts/diagnostics/w07_derive_regions.R")
stopifnot(setequal(w07_derive_regions(c("BOL","CHN","GTM","KAZ","KGZ","MEX","PER","TZA")),
 c("Africa- Eastern & Southern","Central Asia & Eastern Europe","East Asia, SE Asia & Pacific","Latin America & Caribbean")),
 identical(w07_derive_regions(c("NR")),character()),
 identical(w07_derive_regions(character(),lmic_established=TRUE),"LMIC context but regions/countries not explicitly stated"),
 identical(w07_derive_regions(c("GHA","NGA","GHA")),"Africa- Western & Central"),
 inherits(try(w07_derive_regions("USA"),silent=TRUE),"try-error"))
source("scripts/diagnostics/w07_build_response_schema.R")
stopifnot(length(build_w07_schema("prompts/W07_extraction_schema_V3_2.csv")$properties$extraction$properties)==23L,
 length(build_w07_schema("prompts/W07_extraction_schema_V4_1.csv")$properties$extraction$properties)==22L)
cat("Region derivation and schema tests passed.\n")
