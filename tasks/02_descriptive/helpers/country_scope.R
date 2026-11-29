# Author-approved revision: exclude Puerto Rico rather than combine it with US.
# Apply to reference denominators and observed pairs; leave source data unchanged.
OTHER_COUNTRY_EXCLUSIONS <- c("PUERTO RICO", "PUERTO RICO (US)")
is_excluded_other_country <- function(country) {
  toupper(trimws(country)) %in% OTHER_COUNTRY_EXCLUSIONS
}
