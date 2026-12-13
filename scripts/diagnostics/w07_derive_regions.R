# Deterministic post-extraction geography; no API calls or new model evidence.
# An empty country list does not establish an LMIC setting by itself.
w07_derive_regions <- function(countries, mapping_path="user_input/w07_country_region_mapping.csv",
                               lmic_established=FALSE) {
  m <- read.csv(mapping_path, stringsAsFactors=FALSE)
  stopifnot(nrow(m)==131L, !anyDuplicated(m$iso3), !anyNA(m$region),
            all(grepl("^[A-Z]{3}$",m$iso3)), length(unique(m$region))==7L)
  x <- unique(toupper(trimws(as.character(unlist(countries,use.names=FALSE)))))
  x <- x[!is.na(x) & nzchar(x) & x!="NR"]
  if(any(!x %in% m$iso3)) stop("Unknown project country code: ",paste(setdiff(x,m$iso3),collapse=", "))
  if(length(x)) return(sort(unique(m$region[match(x,m$iso3)])))
  if(isTRUE(lmic_established)) return("LMIC context but regions/countries not explicitly stated")
  character()
}

# Add the reporting field after validating the 22-field model response.
# Region provenance is derived, never a fabricated model quotation.
w07_add_derived_regions <- function(extraction, mapping_path="user_input/w07_country_region_mapping.csv",
                                    lmic_established=FALSE) {
  f <- "Countries (where stated)"
  stopifnot(f %in% names(extraction))
  field <- "REGIONS (see separate country list)"
  extraction[[field]] <- list(value=as.list(w07_derive_regions(extraction[[f]]$value,mapping_path,lmic_established)),
                             evidence=list(),
                             note="Programmatically derived from extracted ISO-3 countries; no independent model extraction.")
  extraction
}
# Symmetric score: use this on model and human country lists for the derived-region diagnostic.
# Exclude derived regions from primary extraction performance to avoid double-counting countries.
