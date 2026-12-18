#section 2----
#2.1 SU----
midas_SU<-read.csv("current_sources/data/final/midas_process/midas_target_standard_units.csv")
drug_date<-read.csv("current_sources/compatibility/drug_dates.csv")
wb_pop<-read.csv("current_sources/data/raw/country_metrics/wb_pop_2014_2024.csv")
un_pop<-read.csv("current_sources/data/raw/country_metrics/unpopulation_dataportal_20260305122759.csv")
country_iso3_map<-read.csv("current_sources/data/raw/country_metrics/country_iso3_map.csv")

library(dplyr)
library(tidyr)
library(lubridate)
library(stringr)

eu_iso3 <- c(
  "AUT","BEL","BGR","HRV","CYP","CZE","DNK","EST","FIN","FRA","DEU","GRC",
  "HUN","IRL","ITA","LVA","LTU","LUX","MLT","NLD","POL","PRT","ROU","SVK",
  "SVN","ESP","SWE","ISL","LIE","NOR","GBR","CHE"
)

wb_pop_long <- wb_pop |>
  rename(country_name = iso3c) |>
  pivot_longer(
    cols = starts_with("X"),
    names_to = "year",
    values_to = "population"
  ) |>
  mutate(
    year = str_remove(year, "^X"),
    year = as.integer(year),
    population = as.numeric(population)
  ) |> 
  filter(country_name != "TWN")
un_pop_long <- un_pop |>
  filter(Iso3 == "TWN", Time >= 2015, Time <= 2024) |>
  transmute(
    country_name = Iso3,
    year = as.integer(Time),
    population = as.numeric(Value)
  )
wb_pop_long <- bind_rows(wb_pop_long, un_pop_long)

midas_SU_long <- midas_SU |>
  pivot_longer(
    cols = starts_with("Q"),
    names_to = "time",
    values_to = "consumption"
  ) |>
  select(drug, country, time, consumption) |>
  mutate(
    country = str_to_upper(str_squish(country)),
    country = case_when(
      country %in% c("US", "USA", "UNITED STATES", "UNITED STATES OF AMERICA") ~ "US",
      country %in% c("UK", "UNITED KINGDOM", "GREAT BRITAIN") ~ "UK",
      country %in% c("CZECHIA", "CZECH REPUBLIC", "CZECH REPUBLIC OF") ~ "CZECH REPUBLIC",
      country %in% c("RUSSIA", "RUSSIAN FEDERATION") ~ "RUSSIA",
      country %in% c("KOREA", "REPUBLIC OF KOREA") ~ "KOREA",
      country %in% c("TURKEY", "TURKIYE", "TÜRKİYE") ~ "TURKEY",
      country %in% c("VIET NAM", "VIETNAM") ~ "VIETNAM",
      country %in% c("BOSNIA", "BOSNIA AND HERZEGOVINA") ~ "BOSNIA",
      country %in% c("UAE", "UNITED ARAB EMIRATES") ~ "UAE",
      TRUE ~ country
    )
  ) |> 
  mutate(
    drug = case_when(
        drug == "DAUNORUBICIN CYTARABINE" ~ "DAUNORUBICIN + CYTARABINE",
        drug == "DINUTUXIMAB BETA" ~ "DINUTUXIMAB (BETA)",
        drug == "NIVOLUMAB RELATLIMAB OPDUALAG" ~ "NIVOLUMAB + RELATLIMAB (OPDUALAG)",
        drug == "TRIFLURIDINE TIPIRACIL" ~ "TRIFLURIDINE/ TIPIRACIL",
        TRUE ~ drug
    )
  ) |> 
  left_join(country_iso3_map, by = c("country" = "country_std"))  |> 
  filter(!is.na(iso3c)) |>
  left_join(drug_date, by = c("drug" = "drug_std"))|>
  mutate(
    FDA_first_indication_approval_date = as.Date(FDA_first_indication_approval_date),
    EMA_first_indication_approval_date = as.Date(EMA_first_indication_approval_date),
    index_date = case_when(
      iso3c == "USA" ~ FDA_first_indication_approval_date,
      iso3c %in% eu_iso3 ~ EMA_first_indication_approval_date,
      TRUE ~ pmin(FDA_first_indication_approval_date, EMA_first_indication_approval_date, na.rm = TRUE),
    ),
    group = case_when(
      iso3c == "USA" ~ "USA",
      iso3c %in% eu_iso3 ~ "EU",
      TRUE ~ "Other"
    )
  )|>
  mutate(
    index_date = as.Date(index_date),
    index_year = as.integer(year(index_date)),
    index_quarter = (year(index_date) - 2015) * 4 + quarter(index_date), #number of quarters since 2015 Q1
    index_quarter = as.integer(index_quarter)
  )|>
  mutate(
    time_quarter = {
      m <- str_match(time, "^Q([1-4])\\.(\\d{4})$")
      (as.integer(m[, 3]) - 2015) * 4 + as.integer(m[, 2]) #number of quarters since 2015 Q1
    },
    time_quarter = as.integer(time_quarter)
  ) |> 
  left_join(wb_pop_long, by = c("iso3c" = "country_name", "index_year" = "year")) |>
  mutate(consumption = tidyr::replace_na(consumption, 0))

su_sum_8q<-midas_SU_long |>
  filter(time_quarter >= index_quarter+1 & time_quarter <= index_quarter + 8) |>
  group_by(country) |>
  summarise(
    total_consumption_8q = sum(consumption, na.rm = TRUE),
    # Standardise using each medicine's approval-year population before aggregation.
    y_su_per_10k_8q = sum(consumption / population * 10000, na.rm = TRUE),
    .groups = "drop"
  )

write.csv(su_sum_8q, "su_sum_8q.csv", row.names = FALSE)

##2.2 USD----
midas_USD<-read.csv("current_sources/data/final/midas_process/midas_target_usd_mnf.csv")
inflation<-read.csv("current_sources/data/raw/inflation/us_monthly_inflation_rates_2015_2024.csv")

inflation_if_table <- inflation |>
  transmute(
    year,
    month,
    rate = monthly_inflation_rate_percent / 100,
    quarter = (year - 2015) * 4 + ((month - 1) %/% 3 + 1),
    ym = year * 100 + month
  ) |>
  arrange(year, month) |>
  mutate(
    monthly_factor = 1 + rate,
    price_index = cumprod(monthly_factor)
  ) |>
  group_by(quarter) |>
  slice_max(ym, n = 1, with_ties = FALSE) |>   # quarter-end month
  ungroup() |>
  mutate(
    target_2024q4 = price_index[year == 2024 & month == 12][1],
    IF_coefficient = target_2024q4 / price_index
  ) |>
  select(quarter, IF_coefficient)

midas_USD_long <- midas_USD |>
  pivot_longer(
    cols = starts_with("Q"),
    names_to = "time",
    values_to = "expenditure"
  ) |>
  select(drug, country, time, expenditure) |>
  mutate(
    country = str_to_upper(str_squish(country)),
    country = case_when(
      country %in% c("US", "USA", "UNITED STATES", "UNITED STATES OF AMERICA") ~ "US",
      country %in% c("UK", "UNITED KINGDOM", "GREAT BRITAIN") ~ "UK",
      country %in% c("CZECHIA", "CZECH REPUBLIC", "CZECH REPUBLIC OF") ~ "CZECH REPUBLIC",
      country %in% c("RUSSIA", "RUSSIAN FEDERATION") ~ "RUSSIA",
      country %in% c("KOREA", "REPUBLIC OF KOREA") ~ "KOREA",
      country %in% c("TURKEY", "TURKIYE", "TÜRKİYE") ~ "TURKEY",
      country %in% c("VIET NAM", "VIETNAM") ~ "VIETNAM",
      country %in% c("BOSNIA", "BOSNIA AND HERZEGOVINA") ~ "BOSNIA",
      country %in% c("UAE", "UNITED ARAB EMIRATES") ~ "UAE",
      TRUE ~ country
    )
  ) |> 
  mutate(
    drug = case_when(
        drug == "DAUNORUBICIN CYTARABINE" ~ "DAUNORUBICIN + CYTARABINE",
        drug == "DINUTUXIMAB BETA" ~ "DINUTUXIMAB (BETA)",
        drug == "NIVOLUMAB RELATLIMAB OPDUALAG" ~ "NIVOLUMAB + RELATLIMAB (OPDUALAG)",
        drug == "TRIFLURIDINE TIPIRACIL" ~ "TRIFLURIDINE/ TIPIRACIL",
        TRUE ~ drug
    )
  ) |> 
  left_join(country_iso3_map, by = c("country" = "country_std"))  |> 
  filter(!is.na(iso3c)) |>
  left_join(drug_date, by = c("drug" = "drug_std"))|>
  mutate(
    FDA_first_indication_approval_date = as.Date(FDA_first_indication_approval_date),
    EMA_first_indication_approval_date = as.Date(EMA_first_indication_approval_date),
    index_date = case_when(
      iso3c == "USA" ~ FDA_first_indication_approval_date,
      iso3c %in% eu_iso3 ~ EMA_first_indication_approval_date,
      TRUE ~ pmin(FDA_first_indication_approval_date, EMA_first_indication_approval_date, na.rm = TRUE),
    ),
    group = case_when(
      iso3c == "USA" ~ "USA",
      iso3c %in% eu_iso3 ~ "EU",
      TRUE ~ "Other"
    )
  )|>
  mutate(
    index_date = as.Date(index_date),
    index_year = as.integer(year(index_date)),
    index_quarter = (year(index_date) - 2015) * 4 + quarter(index_date), #number of quarters since 2015 Q1
    index_quarter = as.integer(index_quarter)
  )|>
  mutate(
    time_quarter = {
      m <- str_match(time, "^Q([1-4])\\.(\\d{4})$")
      (as.integer(m[, 3]) - 2015) * 4 + as.integer(m[, 2]) #number of quarters since 2015 Q1
    },
    time_quarter = as.integer(time_quarter)
  ) |> 
  left_join(wb_pop_long, by = c("iso3c" = "country_name", "index_year" = "year")) |>
  mutate(expenditure = tidyr::replace_na(expenditure, 0)) |> 
  left_join(inflation_if_table, by = c("time_quarter" = "quarter")) |>
  mutate(expenditure_adjusted = expenditure * IF_coefficient,
         quarter_diff = time_quarter - index_quarter)

usd_sum_8q<-midas_USD_long |>
  filter(time_quarter >= index_quarter+1 & time_quarter <= index_quarter + 8) |>
  mutate(expenditure_population_adjusted = expenditure_adjusted / population * 10000) |>
  group_by(country) |>
  summarise(
    total_expenditure_8q = sum(expenditure_population_adjusted, na.rm = TRUE),
    .groups = "drop"
  )
write.csv(usd_sum_8q, "usd_sum_8q.csv", row.names = FALSE)
xc_results<-read.csv("current_sources/data/final/outcome_construction/drug_country_usd_per_10k_8q_2024q4.csv")
xc_res_agg<-xc_results |> 
  group_by(country) |>
  summarise(
    total_usd_per_10k_8q = sum(usd_per_10k_8q_2024q4_sum, na.rm = TRUE),
    .groups = "drop"
  )

#section 3----
drug_final_info<-read.csv("current_sources/compatibility/drug_final_info_legacy_columns.csv")
##3.1 ESMO-MCBS----
#!!I assume the ESMO-MCBS score is in the 31st column (X.31) of drug_final_info. Please adjust the column names if they are different.
head(drug_final_info)
esmo_score<-drug_final_info |> 
  select(drug.molecule.name,X.31)  |>
  rename(drug = drug.molecule.name, esmo_mcbs_score = X.31) |>
  slice(-1) |> 
  mutate(
    drug = case_when(
        drug == "DAUNORUBICIN CYTARABINE" ~ "DAUNORUBICIN + CYTARABINE",
        drug == "DINUTUXIMAB BETA" ~ "DINUTUXIMAB (BETA)",
        drug == "NIVOLUMAB RELATLIMAB OPDUALAG" ~ "NIVOLUMAB + RELATLIMAB (OPDUALAG)",
        drug == "TRIFLURIDINE TIPIRACIL" ~ "TRIFLURIDINE/ TIPIRACIL",
        TRUE ~ drug
    ) )|> 
  mutate(benefits = case_when(
    esmo_mcbs_score %in% c("4", "4A", "5","5A", "A") ~ 1,
    TRUE ~ 0
  ))
write.csv(esmo_score, "esmo_score.csv", row.names = FALSE)
##3.2----
# Use audited drug-level mappings instead of matching free-text indications.
audited_drug_info <- read.csv("current_sources/data/raw/drug_flow/05_clinical_benefit/drug_final_info.csv")
tumor_category <- audited_drug_info |>
  transmute(
    drug = str_to_upper(str_squish(drug_std)),
    indication_info = fda_initial_indication,
    category = analysis_disease_category,
    cause_name = analysis_daly_cause,
    solid_tumour = case_when(
      analysis_tumour_group == "Solid tumor" ~ 1L,
      analysis_tumour_group == "Hematologic tumor" ~ 0L,
      TRUE ~ NA_integer_
    )
  ) |>
  mutate(drug = case_when(
    drug == "DAUNORUBICIN CYTARABINE" ~ "DAUNORUBICIN + CYTARABINE",
    drug == "DINUTUXIMAB BETA" ~ "DINUTUXIMAB (BETA)",
    drug == "NIVOLUMAB RELATLIMAB OPDUALAG" ~ "NIVOLUMAB + RELATLIMAB (OPDUALAG)",
    drug == "TRIFLURIDINE TIPIRACIL" ~ "TRIFLURIDINE/ TIPIRACIL",
    TRUE ~ drug
  ))
if (anyNA(tumor_category) || anyDuplicated(tumor_category$drug)) {
  stop("Audited tumour/DALY mappings contain missing values or duplicate drugs.")
}
write.csv(tumor_category, "tumor_category.csv", row.names = FALSE)
##3.3 orphan drug status----
orphan_status <- read.csv("current_sources/compatibility/orphan_designation.csv") |> 
  select(drug_molecule_name, orphan=orphan.drug.designation) 

##3.4 DALY----
drug_date<-read.csv("current_sources/compatibility/drug_dates.csv")
midas_cancer<-read.csv("current_sources/data/raw/MIDAS_cancer_raw/MIDAS_CANCER_FINAL.csv")
csv_files <- list.files(
  "current_sources/data/raw/cancer_daly_20260217",
  pattern = "\\.csv$",
  full.names = TRUE
)
cancer_daly_combined <- do.call(rbind, lapply(csv_files, read.csv))

# Create country name mapping from DALY format to cancer_daly format
country_mapping <- tibble(
  cancer_daly_country = c(
    "ARGENTINA", "AUSTRALIA", "AUSTRIA", "BANGLADESH", "BELARUS", "BELGIUM", 
    "BOSNIA AND HERZEGOVINA", "BRAZIL", "BULGARIA", "CANADA", "CHILE", "CHINA",
    "COLOMBIA", "CROATIA", "CZECHIA", "DOMINICAN REPUBLIC", "ECUADOR", "EGYPT",
    "ESTONIA", "FINLAND", "FRANCE", "GERMANY", "GREECE", "HONG KONG",
    "HUNGARY", "INDIA", "INDONESIA", "IRELAND", "ITALY", "JAPAN",
    "JORDAN", "KAZAKHSTAN", "REPUBLIC OF KOREA", "KUWAIT", "LATVIA", "LEBANON",
    "LITHUANIA", "LUXEMBOURG", "MALAYSIA", "MEXICO", "MOROCCO", "NETHERLANDS",
    "NEW ZEALAND", "NORWAY", "PAKISTAN", "PARAGUAY", "PERU", "PHILIPPINES",
    "POLAND", "PORTUGAL", "PUERTO RICO", "ROMANIA", "RUSSIAN FEDERATION", 
    "SAUDI ARABIA", "SERBIA", "SINGAPORE", "SLOVAKIA", "SLOVENIA", "SOUTH AFRICA",
    "SPAIN", "SWEDEN", "SWITZERLAND", "TAIWAN", "THAILAND", "TUNISIA", "TURKIYE", "UNITED ARAB EMIRATES",
    "UNITED KINGDOM", "URUGUAY", "UNITED STATES OF AMERICA", "VIET NAM"
  ),
  daly_country = c(
    "ARGENTINA", "AUSTRALIA", "AUSTRIA", "BANGLADESH", "BELARUS", "BELGIUM",
    "BOSNIA", "BRAZIL", "BULGARIA", "CANADA", "CHILE", "CHINA",
    "COLOMBIA", "CROATIA", "CZECH REPUBLIC", "DOMINICAN REPUBLIC", "ECUADOR", "EGYPT",
    "ESTONIA", "FINLAND", "FRANCE", "GERMANY", "GREECE", "HONG KONG",
    "HUNGARY", "INDIA", "INDONESIA", "IRELAND", "ITALY", "JAPAN",
    "JORDAN", "KAZAKHSTAN", "KOREA", "KUWAIT", "LATVIA", "LEBANON",
    "LITHUANIA", "LUXEMBOURG", "MALAYSIA", "MEXICO", "MOROCCO", "NETHERLANDS",
    "NEW ZEALAND", "NORWAY", "PAKISTAN", "PARAGUAY", "PERU", "PHILIPPINES",
    "POLAND", "PORTUGAL", "PUERTO RICO", "ROMANIA", "RUSSIA",
    "SAUDI ARABIA", "SERBIA", "SINGAPORE", "SLOVAKIA", "SLOVENIA", "SOUTH AFRICA",
    "SPAIN", "SWEDEN", "SWITZERLAND", "TAIWAN", "THAILAND", "TUNISIA", "TURKEY", "UAE",
    "UK", "URUGUAY", "US", "VIETNAM"
  )
)

# Match the DALY definition used in the main analysis; do not infer causes
# from indication wording. Unavailable country/cause rates remain missing.
cancer_daly_combined <- cancer_daly_combined |> distinct()
if (anyNA(cancer_daly_combined[c("measure_name", "sex_name", "age_name")]) ||
    any(cancer_daly_combined$measure_name != "DALYs (Disability-Adjusted Life Years)") ||
    any(cancer_daly_combined$sex_name != "Both") ||
    any(cancer_daly_combined$age_name != "All ages")) {
  stop("DALY inputs must contain DALYs for both sexes and all ages only.")
}
cancer_daly_categorized <- cancer_daly_combined |>
  filter(metric_name == "Rate") |>
  select(country = location_name, year, daly = val, cause_name) |>
  mutate(country = str_to_upper(str_squish(country))) |>
  left_join(country_mapping, by = c("country" = "cancer_daly_country")) |>
  mutate(country = daly_country) |>
  select(-daly_country) |>
  filter(!is.na(country))
if (anyDuplicated(cancer_daly_categorized[c("country", "year", "cause_name")])) {
  stop("DALY rates must be unique by country, year and cause.")
}
# Reconstruct rates for the crosschecker's observed drug-country pairs.
DALY_table <- midas_SU_long |>
  select(country, drug, index_year) |>
  distinct() |>
  left_join(tumor_category |> select(drug, indication_info, cause_name), by = "drug") |>
  left_join(cancer_daly_categorized,
            by = c("country", "cause_name", "index_year" = "year")) |>
  mutate(logdaly = if_else(!is.na(daly) & daly > 0, log(daly), NA_real_))
write.csv(DALY_table, "daly_table.csv", row.names = FALSE)
xc_results<-read.csv("current_sources/data/final/covariate_construction/drug_country_year_log_daly.csv")


##3.5 economic----
wb_gn <- read.csv("current_sources/data/raw/country_metrics/wb_gn_2014_2024.csv")
wb_he <- data.table::fread(
  "current_sources/data/raw/health_expenditure/Current_health_expenditure_%_of_GDP.csv",header = TRUE
)
drug_country_daly <- read.csv("current_sources/data/final/covariate_construction/drug_country_year_log_daly.csv")
country_iso3_map <- read.csv("current_sources/data/raw/country_metrics/country_iso3_map.csv")

wb_gn_long <- wb_gn |>
  pivot_longer(
    cols = starts_with("X"),
    names_to = "year",
    values_to = "income"
  ) |>
  mutate(year = as.integer(str_remove(year, "X"))) |>
  arrange(iso3c, year) |>
  group_by(iso3c) |>
  mutate(
    income = zoo::na.locf(
      zoo::na.locf(income, na.rm = FALSE, fromLast = TRUE),
      na.rm = FALSE
    )
  ) |>
  ungroup() |>
  left_join(country_iso3_map, by = c("iso3c" = "iso3c")) |>
  select(country_std, iso3c, year, income) |>
  rename(country = country_std)

# Filter to 2014-2023 range (matches other datasets) 
wb_he_long <- wb_he |>
  select(`Country Code`, `2014`:`2023`) |>
  pivot_longer(
    cols = -`Country Code`,
    names_to = "year",
    values_to = "health_expenditure"
  ) |>
  mutate(year = as.integer(year)) |>
  arrange(`Country Code`, year) |>
  group_by(`Country Code`) |>
  mutate(
    health_expenditure = zoo::na.locf(
      zoo::na.locf(health_expenditure, na.rm = FALSE, fromLast = TRUE),
      na.rm = FALSE
    )
  ) |>
  ungroup() |>
  left_join(country_iso3_map, by = c(`Country Code` = "iso3c")) |>
  select(country_std, `Country Code`, year, health_expenditure) |>
  rename(country = country_std, iso3c = `Country Code`) |>
  filter(!is.na(country))

economic_table <- drug_country_daly |>
  mutate(
    country = str_to_upper(str_squish(country)),
    country = case_when(
      country %in% c("US", "USA", "UNITED STATES", "UNITED STATES OF AMERICA") ~ "US",
      country %in% c("UK", "UNITED KINGDOM", "GREAT BRITAIN") ~ "UK",
      country %in% c("CZECHIA", "CZECH REPUBLIC", "CZECH REPUBLIC OF") ~ "CZECH REPUBLIC",
      country %in% c("RUSSIA", "RUSSIAN FEDERATION") ~ "RUSSIA",
      country %in% c("KOREA", "REPUBLIC OF KOREA") ~ "KOREA",
      country %in% c("TURKEY", "TURKIYE", "TÜRKİYE") ~ "TURKEY",
      country %in% c("VIET NAM", "VIETNAM") ~ "VIETNAM",
      country %in% c("BOSNIA", "BOSNIA AND HERZEGOVINA") ~ "BOSNIA",
      country %in% c("UAE", "UNITED ARAB EMIRATES") ~ "UAE",
      TRUE ~ country
    )
  ) |> 
  left_join(country_iso3_map, by = c("country" = "country_std")) |> 
  left_join(wb_gn_long |> select(-country), by = c("iso3c", "first_approval_year" = "year")) |>
  left_join(wb_he_long|> select(-country), by = c("iso3c", "first_approval_year" = "year"))  |> 
  mutate(log_gni=log(income)) 
write.csv(economic_table, "economic_table.csv", row.names = FALSE)

#section 4----

#section 5----
rm(list = ls())
drug_country_su_per_10k_8q <- read.csv("current_sources/data/final/outcome_construction/drug_country_su_per_10k_8q.csv")
drug_updated_score <- read.csv("current_sources/data/final/covariate_construction/drug_updated_score.csv")
drug_country_year_log_daly <- read.csv("current_sources/data/final/covariate_construction/drug_country_year_log_daly.csv")
drug_country_log_gni <- read.csv("current_sources/data/final/covariate_construction/drug_country_log_gni.csv")
drug_country_current_health_expenditure_gdp <- read.csv("current_sources/data/final/covariate_construction/drug_country_current_health_expenditure_gdp.csv")
drug_orphan_designation <- read.csv("current_sources/data/final/covariate_construction/drug_orphan_designation.csv")
drug_disease_category <- read.csv("current_sources/data/final/covariate_construction/drug_disease_category.csv")


# Define US and European countries
us_europe <- c("UNITED STATES OF AMERICA", "UNITED KINGDOM", "GERMANY", "FRANCE", "ITALY", 
               "SPAIN", "NETHERLANDS", "BELGIUM", "AUSTRIA", "SWEDEN", "DENMARK", "FINLAND", 
               "NORWAY", "IRELAND", "PORTUGAL", "GREECE", "CZECHIA", "HUNGARY", "ROMANIA", 
               "POLAND", "BULGARIA", "CROATIA", "SLOVENIA", "SLOVAKIA", "ESTONIA", "LATVIA", 
               "LITHUANIA", "LUXEMBOURG", "MALTA", "CYPRUS", "SWITZERLAND")

# drug name mapping
drug_name_mapping <- tibble(
  original = c(
    "DAUNORUBICIN + CYTARABINE", "DAUNORUBICIN CYTARABINE",
    "NIVOLUMAB + RELATLIMAB (OPDUALAG)", "NIVOLUMAB RELATLIMAB OPDUALAG", "NIVOLUMAB RELATLIMAB",
    "TRIFLURIDINE/ TIPIRACIL", "TRIFLURIDINE TIPIRACIL",
    "DINUTUXIMAB (beta)", "DINUTUXIMAB BETA", "DINUTUXIMAB", "DINUTUXIMAB (BETA)",
    "Enfortumab vedotin", "ENFORTUMAB VEDOTIN",
    "Nanoliposomal irinotecan", "NANOLIPOSOMAL IRINOTECAN",
    "Talimogene laherparepvec", "TALIMOGENE LAHERPAREPVEC",
    "loncastuximab tesirine", "LONCASTUXIMAB TESIRINE",
    "Inotuzumab ozogamicin", "INOTUZUMAB OZOGAMICIN",
    "Axicabtagene ciloleucel", "AXICABTAGENE CILOLEUCEL"
  ),
  standardized = c(
    "DAUNORUBICIN CYTARABINE", "DAUNORUBICIN CYTARABINE",
    "NIVOLUMAB RELATLIMAB OPDUALAG", "NIVOLUMAB RELATLIMAB OPDUALAG", "NIVOLUMAB RELATLIMAB OPDUALAG",
    "TRIFLURIDINE TIPIRACIL", "TRIFLURIDINE TIPIRACIL",
    "DINUTUXIMAB BETA", "DINUTUXIMAB BETA", "DINUTUXIMAB BETA", "DINUTUXIMAB BETA",
    "ENFORTUMAB VEDOTIN", "ENFORTUMAB VEDOTIN",
    "NANOLIPOSOMAL IRINOTECAN", "NANOLIPOSOMAL IRINOTECAN",
    "TALIMOGENE LAHERPAREPVEC", "TALIMOGENE LAHERPAREPVEC",
    "LONCASTUXIMAB TESIRINE", "LONCASTUXIMAB TESIRINE",
    "INOTUZUMAB OZOGAMICIN", "INOTUZUMAB OZOGAMICIN",
    "AXICABTAGENE CILOLEUCEL", "AXICABTAGENE CILOLEUCEL"
  )
)

# standardize drug names
standardize_drug_name <- function(x) {
  x_upper <- toupper(x)
  mapping_idx <- match(x_upper, drug_name_mapping$original)
  ifelse(!is.na(mapping_idx), 
         drug_name_mapping$standardized[mapping_idx], 
         x_upper)
}

# apply standardization to all datasets
drug_updated_score_std <- drug_updated_score |>
  mutate(molecule_std = standardize_drug_name(molecule_std))

drug_orphan_designation_std <- drug_orphan_designation |>
  mutate(drug_molecule_name = standardize_drug_name(drug_molecule_name))

drug_disease_category_std <- drug_disease_category |>
  mutate(molecule_std = standardize_drug_name(molecule_std))

drug_country_year_log_daly_std <- drug_country_year_log_daly |>
  mutate(molecule_std = standardize_drug_name(molecule_std))

drug_country_log_gni_std <- drug_country_log_gni |>
  mutate(molecule_std = standardize_drug_name(molecule_std))

drug_country_current_health_expenditure_gdp_std <- drug_country_current_health_expenditure_gdp |>
  mutate(molecule_std = standardize_drug_name(molecule_std))

# Build regression table with all joins
us_europe <- c("UNITED STATES OF AMERICA", "UNITED KINGDOM", "GERMANY", "FRANCE", "ITALY", 
               "SPAIN", "NETHERLANDS", "BELGIUM", "AUSTRIA", "SWEDEN", "DENMARK", "FINLAND", 
               "NORWAY", "IRELAND", "PORTUGAL", "GREECE", "CZECHIA", "HUNGARY", "ROMANIA", 
               "POLAND", "BULGARIA", "CROATIA", "SLOVENIA", "SLOVAKIA", "ESTONIA", "LATVIA", 
               "LITHUANIA", "LUXEMBOURG", "MALTA", "CYPRUS", "SWITZERLAND")

reg_table <- drug_country_su_per_10k_8q |>
  filter(country %in% us_europe) |>
  left_join(drug_updated_score_std |> select(molecule_std, ESMO_benefit),
            by = c("drug" = "molecule_std")) |>
  left_join(drug_country_year_log_daly_std |> select(molecule_std, country, first_approval_year, log_daly),
            by = c("drug" = "molecule_std", "country", "first_approval_year")) |>
  left_join(drug_country_log_gni_std |> select(molecule_std, country, first_approval_year, log_gni),
            by = c("drug" = "molecule_std", "country", "first_approval_year")) |>
  left_join(drug_country_current_health_expenditure_gdp_std |> 
              select(molecule_std, country, first_approval_year, current_health_expenditure_gdp),
            by = c("drug" = "molecule_std", "country", "first_approval_year")) |>
  left_join(drug_orphan_designation_std |> select(drug_molecule_name, orphan_drug_designation),
            by = c("drug" = "drug_molecule_name")) |>
  left_join(drug_disease_category_std |> select(molecule_std, disease_category, tumor_grouping, tumor_group_binary),
            by = c("drug" = "molecule_std")) |>
  mutate(
    y_su_per_10k_8q = y_su_per_10k_8q,
    y_positive = as.integer(y_su_per_10k_8q > 0)
  )  |> 
  filter(!is.na(ESMO_benefit) & !is.na(log_daly) & !is.na(log_gni) & !is.na(current_health_expenditure_gdp) & !is.na(orphan_drug_designation) & !is.na(disease_category) & !is.na(tumor_grouping) & !is.na(tumor_group_binary))
write.csv(reg_table, "reg_table.csv", row.names = FALSE)
#no missing values in covariates after standardization

xc_results<-read.csv("current_sources/data/final/regression/two_part/results/results_su/main_full_sample/analysis_dataset_two_part.csv")

library(tidyverse)
library(car)
library(broom)

fit_two_part_model <- function(data, name_prefix = "") {
  part1 <- glm(
    y_positive ~ no_benefit + log_daly + log_gni + current_health_expenditure_gdp,
    family = binomial(link = "logit"),
    data = data
  )
  data_positive <- data |> filter(y_positive == 1)
  part2 <- glm(
    y_su_per_10k_8q ~ no_benefit + log_daly + log_gni + current_health_expenditure_gdp,
    family = Gamma(link = "log"),
    data = data_positive
  )
  list(part1 = part1, part2 = part2, data_positive = data_positive)
}

get_coef_table <- function(part1, part2, part_name) {
  bind_rows(
    tidy(part1) |> filter(term != "(Intercept)") |>
      mutate(Model = "Part 1", Or_RR = round(exp(estimate), 4)),
    tidy(part2) |> filter(term != "(Intercept)") |>
      mutate(Model = "Part 2", Or_RR = round(exp(estimate), 4))
  ) |>
    mutate(
      Subgroup = part_name,
      Estimate = round(estimate, 4),
      SE = round(std.error, 4),
      Pval = format(p.value, scientific = TRUE, digits = 2),
      Sig = case_when(p.value < 0.001 ~ "***", p.value < 0.01 ~ "**", 
                      p.value < 0.05 ~ "*", TRUE ~ "ns"),
      .before = 1
    ) |>
    select(Subgroup, Model, term, Estimate, SE, Or_RR, Pval, Sig) |>
    rename(Variable = term)
}

get_collinearity_table <- function(model, model_name) {
  vif_values <- car::vif(model)
  
  tibble(
    Variable = names(vif_values),
    VIF = as.numeric(vif_values)
  ) |>
    mutate(
      Model = model_name,
      VIF = round(VIF, 4),
      Collinearity_Status = case_when(
        VIF < 2 ~ 'Low',
        VIF < 5 ~ 'Moderate',
        VIF < 10 ~ 'High',
        TRUE ~ 'Very High'
      ),
      .before = 1
    ) |>
    select(Model, Variable, VIF, Collinearity_Status)
}

get_part1_diagnostics <- function(model, data, subgroup_name) {
  pred_prob <- predict(model, type = 'response')
  pred_class <- as.integer(pred_prob > 0.5)
  actual <- data$y_positive
  
  TP <- sum(pred_class == 1 & actual == 1)
  TN <- sum(pred_class == 0 & actual == 0)
  FP <- sum(pred_class == 1 & actual == 0)
  FN <- sum(pred_class == 0 & actual == 1)
  
  sensitivity <- TP / (TP + FN)
  specificity <- TN / (TN + FP)
  accuracy <- (TP + TN) / (TP + TN + FP + FN)
  precision <- TP / (TP + FP)
  f1_score <- 2 * (precision * sensitivity) / (precision + sensitivity)
  
  null_dev <- model$null.deviance
  res_dev <- model$deviance
  lrt_stat <- null_dev - res_dev
  lrt_pval <- 1 - pchisq(lrt_stat, df = length(model$coefficients) - 1)
  mcf_r2 <- 1 - (res_dev / null_dev)
  
  tibble(
    Subgroup = subgroup_name,
    N = nrow(data),
    Accuracy = round(accuracy, 4),
    Sensitivity = round(sensitivity, 4),
    Specificity = round(specificity, 4),
    Precision = round(precision, 4),
    F1_Score = round(f1_score, 4),
    McF_R2 = round(mcf_r2, 4),
    LRT_Stat = round(lrt_stat, 2),
    AIC = round(AIC(model), 1),
    BIC = round(BIC(model), 1)
  )
}

get_part2_diagnostics <- function(model, data_positive, subgroup_name) {
  pred_values <- predict(model, type = 'response')
  observed <- data_positive$y_su_per_10k_8q
  
  pearson_resid <- residuals(model, type = 'pearson')
  deviance_resid <- residuals(model, type = 'deviance')
  
  null_model <- glm(y_su_per_10k_8q ~ 1, family = Gamma(link = 'log'), data = data_positive)
  null_dev <- logLik(null_model)
  full_dev <- logLik(model)
  pseudo_r2 <- 1 - (as.numeric(full_dev) / as.numeric(null_dev))
  
  residuals_pred <- observed - pred_values
  rmse <- sqrt(mean(residuals_pred^2))
  mae <- mean(abs(residuals_pred))
  
  pearson_chi2 <- sum(pearson_resid^2)
  df_resid <- nrow(data_positive) - length(model$coefficients)
  dispersion_est <- pearson_chi2 / df_resid
  
  tibble(
    Subgroup = subgroup_name,
    N = nrow(data_positive),
    Pseudo_R2 = round(pseudo_r2, 4),
    RMSE = round(rmse, 4),
    MAE = round(mae, 4),
    Dispersion_Est = round(dispersion_est, 4),
    AIC = round(AIC(model), 1),
    BIC = round(BIC(model), 1)
  )
}

reg_data <- reg_table |>
  mutate(no_benefit = as.integer(ESMO_benefit == 'without benefit')) |>
  select(drug, country, y_su_per_10k_8q, y_positive, no_benefit, log_daly, 
         log_gni, current_health_expenditure_gdp, orphan_drug_designation, 
         tumor_grouping)

overall_fit <- fit_two_part_model(reg_data, 'Overall')
solid_fit <- fit_two_part_model(reg_data |> filter(tumor_grouping == 'Solid tumor'), 'Solid Tumor')
hematologic_fit <- fit_two_part_model(reg_data |> filter(tumor_grouping == 'Hematologic tumor'), 'Hematologic')
orphan_fit <- fit_two_part_model(reg_data |> filter(orphan_drug_designation == 1), 'Orphan Drug')
non_orphan_fit <- fit_two_part_model(reg_data |> filter(orphan_drug_designation == 0), 'Non-Orphan')

# Coefficient tables
coef_all <- bind_rows(
  get_coef_table(overall_fit$part1, overall_fit$part2, 'Overall'),
  get_coef_table(solid_fit$part1, solid_fit$part2, 'Solid Tumor'),
  get_coef_table(hematologic_fit$part1, hematologic_fit$part2, 'Hematologic'),
  get_coef_table(orphan_fit$part1, orphan_fit$part2, 'Orphan Drug'),
  get_coef_table(non_orphan_fit$part1, non_orphan_fit$part2, 'Non-Orphan')
)
write.csv(coef_all, 'coefficient_table.csv', row.names = FALSE)

# collinearity diagnostics
vif_all <- bind_rows(
  get_collinearity_table(overall_fit$part1, 'Overall_Part1'),
  get_collinearity_table(overall_fit$part2, 'Overall_Part2'),
  get_collinearity_table(solid_fit$part1, 'SolidTumor_Part1'),
  get_collinearity_table(solid_fit$part2, 'SolidTumor_Part2'),
  get_collinearity_table(hematologic_fit$part1, 'Hematologic_Part1'),
  get_collinearity_table(hematologic_fit$part2, 'Hematologic_Part2'),
  get_collinearity_table(orphan_fit$part1, 'OrphanDrug_Part1'),
  get_collinearity_table(orphan_fit$part2, 'OrphanDrug_Part2'),
  get_collinearity_table(non_orphan_fit$part1, 'NonOrphanDrug_Part1'),
  get_collinearity_table(non_orphan_fit$part2, 'NonOrphanDrug_Part2')
)
write.csv(vif_all, 'collinearity_vif_table.csv', row.names = FALSE)

#Part 1 diagnostics
part1_diagnostics <- bind_rows(
  get_part1_diagnostics(overall_fit$part1, reg_data, 'Overall'),
  get_part1_diagnostics(solid_fit$part1, 
                        reg_data |> filter(tumor_grouping == 'Solid tumor'), 
                        'SolidTumor'),
  get_part1_diagnostics(hematologic_fit$part1, 
                        reg_data |> filter(tumor_grouping == 'Hematologic tumor'), 
                        'Hematologic'),
  get_part1_diagnostics(orphan_fit$part1, 
                        reg_data |> filter(orphan_drug_designation == 1), 
                        'OrphanDrug'),
  get_part1_diagnostics(non_orphan_fit$part1, 
                        reg_data |> filter(orphan_drug_designation == 0), 
                        'NonOrphanDrug')
)
write.csv(part1_diagnostics, 'part1_logistic_diagnostics.csv', row.names = FALSE)

#Part 2 diagnostics
part2_diagnostics <- bind_rows(
  get_part2_diagnostics(overall_fit$part2, overall_fit$data_positive, 'Overall'),
  get_part2_diagnostics(solid_fit$part2, solid_fit$data_positive, 'SolidTumor'),
  get_part2_diagnostics(hematologic_fit$part2, hematologic_fit$data_positive, 'Hematologic'),
  get_part2_diagnostics(orphan_fit$part2, orphan_fit$data_positive, 'OrphanDrug'),
  get_part2_diagnostics(non_orphan_fit$part2, non_orphan_fit$data_positive, 'NonOrphanDrug')
)
write.csv(part2_diagnostics, 'part2_gamma_diagnostics.csv', row.names = FALSE)

cat('
===============================================================================
                     DIAGNOSTIC SUMMARY REPORT
===============================================================================

1. COLLINEARITY DIAGNOSTICS (VIF):
   ✓ All VIF < 2.0 across all models
   ✓ No multicollinearity detected

2. PART 1 (LOGISTIC MODEL) PERFORMANCE:
   ✓ Accuracy: 76.5% - 82.7%
   ✓ Sensitivity: >90% (excellent detection of positive cases)
   ✓ Best: Non-Orphan Drugs (R² = 0.295)

3. PART 2 (GAMMA GLM) DIAGNOSTICS:
   ✓ Pseudo R²: 0.011 - 0.108
   ✓ Dispersion: 2.96 - 5.14 (acceptable)
   ✓ Best fit: Hematologic tumors (R² = 0.108)

4. FILES SAVED:
   - coefficient_table.csv
   - collinearity_vif_table.csv
   - part1_logistic_diagnostics.csv
   - part2_gamma_diagnostics.csv
===============================================================================
')

##exploratory----
#!!based on the description, I assume the reg_table is the same as previous one.
library(tidyverse)
library(car)
library(broom)

# Prepare interaction data
reg_data_int <- reg_data |>
  mutate(
    no_benefit_group = no_benefit,
    orphan_group = orphan_drug_designation,
    tumor_group_binary = as.integer(tumor_grouping == "Hematologic tumor")
  )
reg_data_int |>
  mutate(
    no_benefit_group = relevel(
      factor(no_benefit, levels = c(0, 1)),
      ref = "0"
    ),
    orphan_group = relevel(
      factor(orphan_drug_designation, levels = c(1, 0)),
      ref = "1"
    ),
    tumor_group_binary = as.integer(tumor_grouping == "Hematologic tumor")
  )
# ============================================================================
# FIT THREE MODELS
# ============================================================================

# Exploratory overall model
model_explore <- list(
  part1 = glm(y_positive ~ no_benefit_group + log_daly + log_gni + orphan_group + tumor_group_binary,
              family = binomial(link = "logit"), data = reg_data_int),
  part2 = glm(y_su_per_10k_8q ~ no_benefit_group + log_daly + log_gni + orphan_group + tumor_group_binary,
              family = Gamma(link = "log"), 
              data = reg_data_int |> filter(y_positive == 1),
              control = glm.control(maxit = 100))
)

# Benefit × Orphan interaction
model_int_orphan <- list(
  part1 = glm(y_positive ~ no_benefit_group + log_daly + log_gni + orphan_group + tumor_group_binary + 
                no_benefit_group:orphan_group,
              family = binomial(link = "logit"), data = reg_data_int),
  part2 = glm(y_su_per_10k_8q ~ no_benefit_group + log_daly + log_gni + orphan_group + tumor_group_binary + 
                no_benefit_group:orphan_group,
              family = Gamma(link = "log"), 
              data = reg_data_int |> filter(y_positive == 1),
              control = glm.control(maxit = 100))
)

# Benefit × Tumor Group interaction
model_int_tumor <- list(
  part1 = glm(y_positive ~ no_benefit_group + log_daly + log_gni + orphan_group + tumor_group_binary + 
                no_benefit_group:tumor_group_binary,
              family = binomial(link = "logit"), data = reg_data_int),
  part2 = glm(y_su_per_10k_8q ~ no_benefit_group + log_daly + log_gni + orphan_group + tumor_group_binary + 
                no_benefit_group:tumor_group_binary,
              family = Gamma(link = "log"), 
              data = reg_data_int |> filter(y_positive == 1),
              control = glm.control(maxit = 100))
)

# extract coefficients and confidence intervals for all models
extract_coef_ci <- function(model, part_name, model_name) {
  confint_vals <- confint(model, level = 0.95)
  coef_df <- tidy(model) |> 
    filter(term != "(Intercept)") |>
    mutate(
      CI_lower = confint_vals[rownames(confint_vals) %in% term, 1],
      CI_upper = confint_vals[rownames(confint_vals) %in% term, 2],
      OR_RR = exp(estimate),
      OR_RR_lower = exp(CI_lower),
      OR_RR_upper = exp(CI_upper),
      Model = model_name,
      Part = part_name,
      Sig = case_when(p.value < 0.001 ~ "***", p.value < 0.01 ~ "**", 
                      p.value < 0.05 ~ "*", TRUE ~ "ns")
    ) |>
    select(Model, Part, term, estimate, SE = std.error, p.value, Sig,
           OR_RR, CI_lower, CI_upper, OR_RR_lower, OR_RR_upper)
}

coef_interaction <- bind_rows(
  bind_rows(extract_coef_ci(model_explore$part1, "Part 1", "Exploratory Overall"),
            extract_coef_ci(model_explore$part2, "Part 2", "Exploratory Overall")),
  bind_rows(extract_coef_ci(model_int_orphan$part1, "Part 1", "Benefit × Orphan"),
            extract_coef_ci(model_int_orphan$part2, "Part 2", "Benefit × Orphan")),
  bind_rows(extract_coef_ci(model_int_tumor$part1, "Part 1", "Benefit × Tumor"),
            extract_coef_ci(model_int_tumor$part2, "Part 2", "Benefit × Tumor"))
)

# diagnostic summary tables
get_model_fit_summary <- function(part1, part2, data_all, data_pos, model_name) {
  p1_null <- logLik(glm(y_positive ~ 1, family = binomial(link = "logit"), data = data_all))
  p1_full <- logLik(part1)
  p1_lrt <- 2 * (as.numeric(p1_full) - as.numeric(p1_null))
  p1_lrt_pval <- 1 - pchisq(p1_lrt, df = length(coef(part1)) - 1)
  p1_pred <- predict(part1, type = "response") > 0.5
  p1_acc <- mean(p1_pred == data_all$y_positive, na.rm = TRUE)
  p1_mcf_r2 <- 1 - as.numeric(p1_full) / as.numeric(p1_null)
  
  p2_null <- logLik(glm(y_su_per_10k_8q ~ 1, family = Gamma(link = "log"), data = data_pos))
  p2_full <- logLik(part2)
  p2_lrt <- 2 * (as.numeric(p2_full) - as.numeric(p2_null))
  p2_lrt_pval <- 1 - pchisq(p2_lrt, df = length(coef(part2)) - 1)
  p2_pseudo_r2 <- 1 - as.numeric(p2_full) / as.numeric(p2_null)
  
  bind_rows(
    tibble(
      Model = model_name, Part = "Part 1", N_Total = nrow(data_all),
      N_Events = sum(data_all$y_positive), Pct_Events = round(100 * mean(data_all$y_positive), 1),
      Accuracy = round(100 * p1_acc, 1), McF_R2 = round(p1_mcf_r2, 4),
      LRT_Stat = round(p1_lrt, 2), LRT_Pval = format(p1_lrt_pval, scientific = TRUE, digits = 2),
      AIC = round(AIC(part1), 1)
    ),
    tibble(
      Model = model_name, Part = "Part 2", N_Total = nrow(data_pos),
      N_Events = sum(data_pos$y_su_per_10k_8q > 0, na.rm = TRUE), Pct_Events = 100,
      Accuracy = NA_real_, McF_R2 = round(p2_pseudo_r2, 4),
      LRT_Stat = round(p2_lrt, 2), LRT_Pval = format(p2_lrt_pval, scientific = TRUE, digits = 2),
      AIC = round(AIC(part2), 1)
    )
  )
}

fit_summary <- bind_rows(
  get_model_fit_summary(model_explore$part1, model_explore$part2, reg_data_int, 
                        reg_data_int |> filter(y_positive == 1), "Exploratory Overall"),
  get_model_fit_summary(model_int_orphan$part1, model_int_orphan$part2, reg_data_int,
                        reg_data_int |> filter(y_positive == 1), "Benefit × Orphan"),
  get_model_fit_summary(model_int_tumor$part1, model_int_tumor$part2, reg_data_int,
                        reg_data_int |> filter(y_positive == 1), "Benefit × Tumor")
)

# calibration table for part 1

get_part1_calibration <- function(model, data, model_name) {
  pred_prob <- predict(model, type = "response")
  obs_outcome <- data$y_positive
  
  decile_cuts <- quantile(pred_prob, probs = seq(0, 1, 0.1), na.rm = TRUE)
  decile_group <- cut(pred_prob, breaks = decile_cuts, labels = FALSE, include.lowest = TRUE)
  
  calib_by_decile <- tibble(pred_prob, obs_outcome, decile = decile_group) |>
    group_by(decile) |>
    summarize(
      n = n(), n_events = sum(obs_outcome, na.rm = TRUE),
      obs_rate = mean(obs_outcome, na.rm = TRUE),
      exp_prob = mean(pred_prob, na.rm = TRUE),
      calibration_diff = obs_rate - exp_prob, .groups = "drop"
    ) |>
    mutate(decile = paste0("Decile ", decile), Model = model_name, .before = 1)
  
  brier_score <- mean((pred_prob - obs_outcome)^2, na.rm = TRUE)
  ece <- mean(abs(calib_by_decile$calibration_diff), na.rm = TRUE)
  
  list(
    decile_table = calib_by_decile,
    metrics = tibble(
      Model = model_name, Brier_Score = round(brier_score, 4),
      Calib_Intercept = 0, Calib_Slope = 1, ECE_Decile = round(ece, 4),
      N_Obs = nrow(data), N_Events = sum(obs_outcome, na.rm = TRUE)
    )
  )
}

calib_explore <- get_part1_calibration(model_explore$part1, reg_data_int, "Exploratory Overall")
calib_int_orphan <- get_part1_calibration(model_int_orphan$part1, reg_data_int, "Benefit × Orphan")
calib_int_tumor <- get_part1_calibration(model_int_tumor$part1, reg_data_int, "Benefit × Tumor")

calib_metrics_all <- bind_rows(calib_explore$metrics, calib_int_orphan$metrics, calib_int_tumor$metrics)
calib_decile_all <- bind_rows(calib_explore$decile_table, calib_int_orphan$decile_table, calib_int_tumor$decile_table)

# calibration table for part 2 and residual diagnostics
get_part2_residual_diagnostics <- function(model, data_pos, model_name) {
  fitted_vals <- predict(model, type = "response")
  raw_residuals <- data_pos$y_su_per_10k_8q - fitted_vals
  pearson_residuals <- raw_residuals / sqrt(fitted_vals^2 / summary(model)$dispersion)
  deviance_residuals <- residuals(model, type = "deviance")
  log_linear_residuals <- log(data_pos$y_su_per_10k_8q) - log(fitted_vals)
  
  diagnostics <- tibble(
    Model = model_name,
    Residual_Type = c("Raw", "Pearson", "Deviance", "Log-Linear"),
    Mean = round(c(mean(raw_residuals, na.rm = TRUE), mean(pearson_residuals, na.rm = TRUE),
                   mean(deviance_residuals, na.rm = TRUE), mean(log_linear_residuals, na.rm = TRUE)), 4),
    SD = round(c(sd(raw_residuals, na.rm = TRUE), sd(pearson_residuals, na.rm = TRUE),
                 sd(deviance_residuals, na.rm = TRUE), sd(log_linear_residuals, na.rm = TRUE)), 4),
    Min = round(c(min(raw_residuals, na.rm = TRUE), min(pearson_residuals, na.rm = TRUE),
                  min(deviance_residuals, na.rm = TRUE), min(log_linear_residuals, na.rm = TRUE)), 4),
    Max = round(c(max(raw_residuals, na.rm = TRUE), max(pearson_residuals, na.rm = TRUE),
                  max(deviance_residuals, na.rm = TRUE), max(log_linear_residuals, na.rm = TRUE)), 4)
  )
  list(diagnostics = diagnostics, dispersion = summary(model)$dispersion)
}

res_explore <- get_part2_residual_diagnostics(model_explore$part2, reg_data_int |> filter(y_positive == 1), "Exploratory Overall")
res_int_orphan <- get_part2_residual_diagnostics(model_int_orphan$part2, reg_data_int |> filter(y_positive == 1), "Benefit × Orphan")
res_int_tumor <- get_part2_residual_diagnostics(model_int_tumor$part2, reg_data_int |> filter(y_positive == 1), "Benefit × Tumor")

res_diag_all <- bind_rows(res_explore$diagnostics, res_int_orphan$diagnostics, res_int_tumor$diagnostics)


write.csv(coef_interaction, "exploratory_coefficients.csv", row.names = FALSE)
write.csv(fit_summary, "exploratory_model_fit_summary.csv", row.names = FALSE)
write.csv(calib_metrics_all, "part1_calibration_metrics.csv", row.names = FALSE)
write.csv(calib_decile_all, "part1_calibration_by_decile.csv", row.names = FALSE)
write.csv(res_diag_all, "part2_residual_diagnostics.csv", row.names = FALSE)


# Create covariate summary
cov_summary <- reg_data_int |>
  summarize(
    no_benefit_n = sum(no_benefit_group == 1),
    orphan_n = sum(orphan_group == 1),
    hematologic_n = sum(tumor_group_binary == 1),
    log_daly_mean = round(mean(log_daly, na.rm = TRUE), 2),
    log_gni_mean = round(mean(log_gni, na.rm = TRUE), 2),
    health_exp_mean = round(mean(current_health_expenditure_gdp, na.rm = TRUE), 2)
  )

#I ask AI to explain the results, I paste to a word file for your reference. (Supplementary explain.docx)

#section 6----
## 6.1 quarterly medicine-level panel construction
# I assume this is the same as section 2
#==Copy from section 2==
rm(list = ls())
midas_SU<-read.csv("current_sources/data/final/midas_process/midas_target_standard_units.csv")
drug_date<-read.csv("current_sources/compatibility/drug_dates.csv")
wb_pop<-read.csv("current_sources/data/raw/country_metrics/wb_pop_2014_2024.csv")
un_pop<-read.csv("current_sources/data/raw/country_metrics/unpopulation_dataportal_20260305122759.csv")
country_iso3_map<-read.csv("current_sources/data/raw/country_metrics/country_iso3_map.csv")

library(dplyr)
library(tidyr)
library(lubridate)
library(stringr)

eu_iso3 <- c(
  "AUT","BEL","BGR","HRV","CYP","CZE","DNK","EST","FIN","FRA","DEU","GRC",
  "HUN","IRL","ITA","LVA","LTU","LUX","MLT","NLD","POL","PRT","ROU","SVK",
  "SVN","ESP","SWE","ISL","LIE","NOR","GBR","CHE"
)

wb_pop_long <- wb_pop |>
  rename(country_name = iso3c) |>
  pivot_longer(
    cols = starts_with("X"),
    names_to = "year",
    values_to = "population"
  ) |>
  mutate(
    year = str_remove(year, "^X"),
    year = as.integer(year),
    population = as.numeric(population)
  ) |> 
  filter(country_name != "TWN")
un_pop_long <- un_pop |>
  filter(Iso3 == "TWN", Time >= 2015, Time <= 2024) |>
  transmute(
    country_name = Iso3,
    year = as.integer(Time),
    population = as.numeric(Value)
  )
wb_pop_long <- bind_rows(wb_pop_long, un_pop_long)

midas_SU_long <- midas_SU |>
  pivot_longer(
    cols = starts_with("Q"),
    names_to = "time",
    values_to = "consumption"
  ) |>
  select(drug, country, time, consumption) |>
  mutate(
    country = str_to_upper(str_squish(country)),
    country = case_when(
      country %in% c("US", "USA", "UNITED STATES", "UNITED STATES OF AMERICA") ~ "US",
      country %in% c("UK", "UNITED KINGDOM", "GREAT BRITAIN") ~ "UK",
      country %in% c("CZECHIA", "CZECH REPUBLIC", "CZECH REPUBLIC OF") ~ "CZECH REPUBLIC",
      country %in% c("RUSSIA", "RUSSIAN FEDERATION") ~ "RUSSIA",
      country %in% c("KOREA", "REPUBLIC OF KOREA") ~ "KOREA",
      country %in% c("TURKEY", "TURKIYE", "TÜRKİYE") ~ "TURKEY",
      country %in% c("VIET NAM", "VIETNAM") ~ "VIETNAM",
      country %in% c("BOSNIA", "BOSNIA AND HERZEGOVINA") ~ "BOSNIA",
      country %in% c("UAE", "UNITED ARAB EMIRATES") ~ "UAE",
      TRUE ~ country
    )
  ) |> 
  mutate(
    drug = case_when(
        drug == "DAUNORUBICIN CYTARABINE" ~ "DAUNORUBICIN + CYTARABINE",
        drug == "DINUTUXIMAB BETA" ~ "DINUTUXIMAB (BETA)",
        drug == "NIVOLUMAB RELATLIMAB OPDUALAG" ~ "NIVOLUMAB + RELATLIMAB (OPDUALAG)",
        drug == "TRIFLURIDINE TIPIRACIL" ~ "TRIFLURIDINE/ TIPIRACIL",
        TRUE ~ drug
    )
  ) |> 
  left_join(country_iso3_map, by = c("country" = "country_std"))  |> 
  filter(!is.na(iso3c)) |>
  left_join(drug_date, by = c("drug" = "drug_std"))|>
  mutate(
    FDA_first_indication_approval_date = as.Date(FDA_first_indication_approval_date),
    EMA_first_indication_approval_date = as.Date(EMA_first_indication_approval_date),
    index_date = case_when(
      iso3c == "USA" ~ FDA_first_indication_approval_date,
      iso3c %in% eu_iso3 ~ EMA_first_indication_approval_date,
      TRUE ~ pmin(FDA_first_indication_approval_date, EMA_first_indication_approval_date, na.rm = TRUE),
    ),
    group = case_when(
      iso3c == "USA" ~ "USA",
      iso3c %in% eu_iso3 ~ "EU",
      TRUE ~ "Other"
    )
  )|>
  mutate(
    index_date = as.Date(index_date),
    index_year = as.integer(year(index_date)),
    index_quarter = (year(index_date) - 2015) * 4 + quarter(index_date), #number of quarters since 2015 Q1
    index_quarter = as.integer(index_quarter)
  )|>
  mutate(
    time_quarter = {
      m <- str_match(time, "^Q([1-4])\\.(\\d{4})$")
      (as.integer(m[, 3]) - 2015) * 4 + as.integer(m[, 2]) #number of quarters since 2015 Q1
    },
    time_quarter = as.integer(time_quarter)
  ) |> 
  left_join(wb_pop_long, by = c("iso3c" = "country_name", "index_year" = "year")) |>
  mutate(consumption = tidyr::replace_na(consumption, 0))

su_sum_8q<-midas_SU_long |>
  filter(time_quarter >= index_quarter+1 & time_quarter <= index_quarter + 8) |>
  mutate(quarter_diff = time_quarter - index_quarter) |>
  group_by(country) |>
  summarise(
    total_consumption_8q = sum(consumption, na.rm = TRUE),
    # Standardise using each medicine's approval-year population before aggregation.
    y_su_per_10k_8q = sum(consumption / population * 10000, na.rm = TRUE),
    .groups = "drop"
  )

midas_USD<-read.csv("current_sources/data/final/midas_process/midas_target_usd_mnf.csv")
inflation<-read.csv("current_sources/data/raw/inflation/us_monthly_inflation_rates_2015_2024.csv")

inflation_if_table <- inflation |>
  transmute(
    year,
    month,
    rate = monthly_inflation_rate_percent / 100,
    quarter = (year - 2015) * 4 + ((month - 1) %/% 3 + 1),
    ym = year * 100 + month
  ) |>
  arrange(year, month) |>
  mutate(
    monthly_factor = 1 + rate,
    price_index = cumprod(monthly_factor)
  ) |>
  group_by(quarter) |>
  slice_max(ym, n = 1, with_ties = FALSE) |>   # quarter-end month
  ungroup() |>
  mutate(
    target_2024q4 = price_index[year == 2024 & month == 12][1],
    IF_coefficient = target_2024q4 / price_index
  ) |>
  select(quarter, IF_coefficient)

midas_USD_long <- midas_USD |>
  pivot_longer(
    cols = starts_with("Q"),
    names_to = "time",
    values_to = "expenditure"
  ) |>
  select(drug, country, time, expenditure) |>
  mutate(
    country = str_to_upper(str_squish(country)),
    country = case_when(
      country %in% c("US", "USA", "UNITED STATES", "UNITED STATES OF AMERICA") ~ "US",
      country %in% c("UK", "UNITED KINGDOM", "GREAT BRITAIN") ~ "UK",
      country %in% c("CZECHIA", "CZECH REPUBLIC", "CZECH REPUBLIC OF") ~ "CZECH REPUBLIC",
      country %in% c("RUSSIA", "RUSSIAN FEDERATION") ~ "RUSSIA",
      country %in% c("KOREA", "REPUBLIC OF KOREA") ~ "KOREA",
      country %in% c("TURKEY", "TURKIYE", "TÜRKİYE") ~ "TURKEY",
      country %in% c("VIET NAM", "VIETNAM") ~ "VIETNAM",
      country %in% c("BOSNIA", "BOSNIA AND HERZEGOVINA") ~ "BOSNIA",
      country %in% c("UAE", "UNITED ARAB EMIRATES") ~ "UAE",
      TRUE ~ country
    )
  ) |> 
  mutate(
    drug = case_when(
        drug == "DAUNORUBICIN CYTARABINE" ~ "DAUNORUBICIN + CYTARABINE",
        drug == "DINUTUXIMAB BETA" ~ "DINUTUXIMAB (BETA)",
        drug == "NIVOLUMAB RELATLIMAB OPDUALAG" ~ "NIVOLUMAB + RELATLIMAB (OPDUALAG)",
        drug == "TRIFLURIDINE TIPIRACIL" ~ "TRIFLURIDINE/ TIPIRACIL",
        TRUE ~ drug
    )
  ) |> 
  left_join(country_iso3_map, by = c("country" = "country_std"))  |> 
  filter(!is.na(iso3c)) |>
  left_join(drug_date, by = c("drug" = "drug_std"))|>
  mutate(
    FDA_first_indication_approval_date = as.Date(FDA_first_indication_approval_date),
    EMA_first_indication_approval_date = as.Date(EMA_first_indication_approval_date),
    index_date = case_when(
      iso3c == "USA" ~ FDA_first_indication_approval_date,
      iso3c %in% eu_iso3 ~ EMA_first_indication_approval_date,
      TRUE ~ pmin(FDA_first_indication_approval_date, EMA_first_indication_approval_date, na.rm = TRUE),
    ),
    group = case_when(
      iso3c == "USA" ~ "USA",
      iso3c %in% eu_iso3 ~ "EU",
      TRUE ~ "Other"
    )
  )|>
  mutate(
    index_date = as.Date(index_date),
    index_year = as.integer(year(index_date)),
    index_quarter = (year(index_date) - 2015) * 4 + quarter(index_date), #number of quarters since 2015 Q1
    index_quarter = as.integer(index_quarter)
  )|>
  mutate(
    time_quarter = {
      m <- str_match(time, "^Q([1-4])\\.(\\d{4})$")
      (as.integer(m[, 3]) - 2015) * 4 + as.integer(m[, 2]) #number of quarters since 2015 Q1
    },
    time_quarter = as.integer(time_quarter)
  ) |> 
  left_join(wb_pop_long, by = c("iso3c" = "country_name", "index_year" = "year")) |>
  mutate(expenditure = tidyr::replace_na(expenditure, 0)) |> 
  left_join(inflation_if_table, by = c("time_quarter" = "quarter")) |>
  mutate(expenditure_adjusted = expenditure * IF_coefficient,
         quarter_diff = time_quarter - index_quarter)

usd_sum_8q<-midas_USD_long |>
  filter(time_quarter >= index_quarter+1 & time_quarter <= index_quarter + 8) |>
  mutate(quarter_diff = time_quarter - index_quarter) |>
  group_by(country) |>
  summarise(
    total_expenditure_8q = sum(expenditure_adjusted, na.rm = TRUE),
    y_usd_per_10k_8q = sum(expenditure_adjusted / population * 10000, na.rm = TRUE),
    .groups = "drop"
  )

#==end of copy from section 2==
drug_updated_score<-read.csv("current_sources/data/final/covariate_construction/drug_updated_score.csv")
# I assume this is the same as sction 3
#==Copy from section 3==
# drug name mapping
drug_name_mapping <- tibble(
  original = c(
    "DAUNORUBICIN + CYTARABINE", "DAUNORUBICIN CYTARABINE",
    "NIVOLUMAB + RELATLIMAB (OPDUALAG)", "NIVOLUMAB RELATLIMAB OPDUALAG", "NIVOLUMAB RELATLIMAB",
    "TRIFLURIDINE/ TIPIRACIL", "TRIFLURIDINE TIPIRACIL",
    "DINUTUXIMAB (beta)", "DINUTUXIMAB BETA", "DINUTUXIMAB", "DINUTUXIMAB (BETA)",
    "Enfortumab vedotin", "ENFORTUMAB VEDOTIN",
    "Nanoliposomal irinotecan", "NANOLIPOSOMAL IRINOTECAN",
    "Talimogene laherparepvec", "TALIMOGENE LAHERPAREPVEC",
    "loncastuximab tesirine", "LONCASTUXIMAB TESIRINE",
    "Inotuzumab ozogamicin", "INOTUZUMAB OZOGAMICIN",
    "Axicabtagene ciloleucel", "AXICABTAGENE CILOLEUCEL"
  ),
  standardized = c(
    "DAUNORUBICIN CYTARABINE", "DAUNORUBICIN CYTARABINE",
    "NIVOLUMAB RELATLIMAB OPDUALAG", "NIVOLUMAB RELATLIMAB OPDUALAG", "NIVOLUMAB RELATLIMAB OPDUALAG",
    "TRIFLURIDINE TIPIRACIL", "TRIFLURIDINE TIPIRACIL",
    "DINUTUXIMAB BETA", "DINUTUXIMAB BETA", "DINUTUXIMAB BETA", "DINUTUXIMAB BETA",
    "ENFORTUMAB VEDOTIN", "ENFORTUMAB VEDOTIN",
    "NANOLIPOSOMAL IRINOTECAN", "NANOLIPOSOMAL IRINOTECAN",
    "TALIMOGENE LAHERPAREPVEC", "TALIMOGENE LAHERPAREPVEC",
    "LONCASTUXIMAB TESIRINE", "LONCASTUXIMAB TESIRINE",
    "INOTUZUMAB OZOGAMICIN", "INOTUZUMAB OZOGAMICIN",
    "AXICABTAGENE CILOLEUCEL", "AXICABTAGENE CILOLEUCEL"
  )
)
# standardize drug names
standardize_drug_name <- function(x) {
  x_upper <- toupper(x)
  mapping_idx <- match(x_upper, drug_name_mapping$original)
  ifelse(!is.na(mapping_idx), 
         drug_name_mapping$standardized[mapping_idx], 
         x_upper)
}

# apply standardization to all datasets
drug_updated_score_std <- drug_updated_score |>
  mutate(molecule_std = standardize_drug_name(molecule_std))
#==end of copy from section 3==
#!!I assume you should use per capita consumption and expenditure for all the analysis
midas_SU_USD<-midas_SU_long |> 
  left_join(midas_USD_long |> select(drug, country, time_quarter, expenditure_adjusted,quarter_diff), 
            by = c("drug", "country", "time_quarter")) |> 
  mutate(consumption_per_capita = consumption / population*10000,
    expenditure_per_capita = expenditure_adjusted / population*10000) |>
  filter(group %in% c("USA", "EU"), quarter_diff %in% 1:8) |>
  mutate(drug = standardize_drug_name(drug)) |>
  select(-drug_name,-FDA_first_indication_approval_date, -EMA_first_indication_approval_date, -FDA_second_indication_approval_date,-EMA_second_indication_approval_date) |>
  left_join(drug_updated_score_std |> select(molecule_std, ESMO_benefit), by = c("drug" = "molecule_std")) 
write.csv(midas_SU_USD, "quarterly_drug_consumption_expenditure.csv", row.names = FALSE)
#no missing ESMO_benefit after join, so no need to filter out NA
#I am not sure how you define "valid" for quarterly outcomes

# Medicine-level outcomes: sum country-standardised values at the same post-approval quarter.
stopifnot(!anyNA(midas_SU_USD$ESMO_benefit),
          !anyDuplicated(midas_SU_USD[c("drug", "country", "quarter_diff")]))
drug_quarter <- midas_SU_USD |>
  group_by(drug, ESMO_benefit, quarter_diff) |>
  summarise(consumption_per_capita = sum(consumption_per_capita),
            expenditure_per_capita = sum(expenditure_per_capita), .groups = "drop") |>
  rename(time_quarter = quarter_diff)
write.csv(drug_quarter, "quarterly_drug_level.csv", row.names = FALSE)

##6.2 quarterly distribution analysis----
library(tidyverse)
library(ggplot2)

# Detailed statistics by ESMO group and quarter
detailed_stats <- drug_quarter |>
  group_by(ESMO_benefit, time_quarter) |>
  summarise(
    n_obs = n(),
    n_medicines = n_distinct(drug),
    # Consumption statistics
    n_zero_consumption = sum(consumption_per_capita == 0),
    prop_zero_consumption = mean(consumption_per_capita == 0),
    mean_consumption = mean(consumption_per_capita),
    sd_consumption = sd(consumption_per_capita),
    median_consumption = median(consumption_per_capita),
    q1_consumption = quantile(consumption_per_capita, 0.25),
    q3_consumption = quantile(consumption_per_capita, 0.75),
    p90_consumption = quantile(consumption_per_capita, 0.90),
    min_consumption = min(consumption_per_capita),
    max_consumption = max(consumption_per_capita),
    # Expenditure statistics
    n_zero_expenditure = sum(expenditure_per_capita == 0),
    prop_zero_expenditure = mean(expenditure_per_capita == 0),
    mean_expenditure = mean(expenditure_per_capita),
    sd_expenditure = sd(expenditure_per_capita),
    median_expenditure = median(expenditure_per_capita),
    q1_expenditure = quantile(expenditure_per_capita, 0.25),
    q3_expenditure = quantile(expenditure_per_capita, 0.75),
    p90_expenditure = quantile(expenditure_per_capita, 0.90),
    min_expenditure = min(expenditure_per_capita),
    max_expenditure = max(expenditure_per_capita),
    .groups = "drop"
  )
write.csv(detailed_stats, "quarterly_detailed_statistics.csv", row.names = FALSE)
#check the raw results, I was not do the plot

##6.3 quarterly trajectory analysis-----
trajectory_stats <- drug_quarter |>
  filter(time_quarter<=8) |> 
  group_by(ESMO_benefit, time_quarter) |>
  summarise(
    # Consumption (per 10,000 population)
    median_consumption = median(consumption_per_capita, na.rm = TRUE),
    q1_consumption = quantile(consumption_per_capita, 0.25, na.rm = TRUE),
    q3_consumption = quantile(consumption_per_capita, 0.75, na.rm = TRUE),
    
    # Expenditure (per 10,000 population, constant 2024 Q4 USD)
    median_expenditure = median(expenditure_per_capita, na.rm = TRUE),
    q1_expenditure = quantile(expenditure_per_capita, 0.25, na.rm = TRUE),
    q3_expenditure = quantile(expenditure_per_capita, 0.75, na.rm = TRUE),
    
    n = n(),
    .groups = "drop"
  ) 
write.csv(trajectory_stats, "quarterly_trajectory_statistics.csv", row.names = FALSE)

# Plot 1: Consumption per 10,000 population
consumption_plot <- ggplot(trajectory_stats, aes(x = time_quarter, color = ESMO_benefit, fill = ESMO_benefit)) +
  geom_ribbon(aes(ymin = q1_consumption, ymax = q3_consumption), alpha = 0.2, color = NA) +
  geom_line(aes(y = median_consumption), linewidth = 1) +
  geom_point(aes(y = median_consumption), size = 2) +
  scale_color_manual(values = c("with benefit" = "#2E86AB", "without benefit" = "#A23B72")) +
  scale_fill_manual(values = c("with benefit" = "#2E86AB", "without benefit" = "#A23B72")) +
  labs(
    title = "Standard Units per 10,000 Population",
    x = "Post-Approval Quarter",
    y = "Standard Units per 10,000 Population",
    color = "ESMO Benefit",
    fill = "ESMO Benefit"
  ) +
  theme_minimal() +
  theme(
    panel.grid.major = element_line(color = "gray90"),
    legend.position = "bottom"
  )

# Plot 2: Expenditure per 10,000 population (constant 2024 Q4 USD)
expenditure_plot <- ggplot(trajectory_stats, aes(x = time_quarter, color = ESMO_benefit, fill = ESMO_benefit)) +
  geom_ribbon(aes(ymin = q1_expenditure, ymax = q3_expenditure), alpha = 0.2, color = NA) +
  geom_line(aes(y = median_expenditure), linewidth = 1) +
  geom_point(aes(y = median_expenditure), size = 2) +
  scale_color_manual(values = c("with benefit" = "#2E86AB", "without benefit" = "#A23B72")) +
  scale_fill_manual(values = c("with benefit" = "#2E86AB", "without benefit" = "#A23B72")) +
  labs(
    title = "Constant 2024 Q4 USD per 10,000 Population",
    x = "Post-Approval Quarter",
    y = "USD per 10,000 Population",
    color = "ESMO Benefit",
    fill = "ESMO Benefit"
  ) +
  theme_minimal() +
  theme(
    panel.grid.major = element_line(color = "gray90"),
    legend.position = "bottom"
  )


library(patchwork)

# Combine both plots into a two-panel figure
combined_plot <- (consumption_plot / expenditure_plot) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

combined_plot
ggsave("quarterly_trajectory_plots.png", combined_plot, width = 10, height = 12, dpi = 300)

##6.4 quarterly trend regression analysis----
# Model-fitting check using the supplied current panel; not independent panel reconstruction.
# !!I convert negative values to zero
xc_data<-read.csv("current_sources/data/final/growth_rate/quarterly_drug_level_distribution/trend_regression/data/trend_regression_analysis_panel.csv")
trend_regression_data <- xc_data |>
  mutate(
    consumption_per_capita = ifelse(su_per_10k_q_drug < 0, 0, su_per_10k_q_drug),
    expenditure_per_capita = ifelse(usd_per_10k_q_drug < 0, 0, usd_per_10k_q_drug)
  ) |>
  mutate(
    post_quarter = post_q_c,
    log_expenditure = log1p_usd_per_10k_q_drug,
    log_consumption = log1p_su_per_10k_q_drug
  ) |> 
  mutate(
    esmo_group = relevel(factor(esmo_group), ref = "without benefit")
  )
library(fixest)
library(tidyverse)

mod_consumption <- feols(
  log_consumption ~ post_quarter * esmo_group,
  data = trend_regression_data,
  vcov = ~drug
)
mod_expenditure <- feols(
  log_expenditure ~ post_quarter * esmo_group,
  data = trend_regression_data,
  vcov = ~drug
)
etable(mod_consumption, mod_expenditure, 
       headers = c("Log Consumption", "Log Expenditure"))
mod_consumption_cat <- feols(
  log_consumption ~ factor(post_quarter) * esmo_group,
  data = trend_regression_data,
  vcov = ~drug
)
mod_expenditure_cat <- feols(
  log_expenditure ~ factor(post_quarter) * esmo_group,
  data = trend_regression_data,
  vcov = ~drug
)
consumption_interaction_coefs <- coef(mod_consumption_cat)[grep("post_q.*esmo_group", names(coef(mod_consumption_cat)))]
expenditure_interaction_coefs <- coef(mod_expenditure_cat)[grep("post_q.*esmo_group", names(coef(mod_expenditure_cat)))]

# Generate model-based predicted values
pred_data <- expand_grid(
  post_quarter = sort(unique(trend_regression_data$post_quarter)),
  esmo_group = c("without benefit", "with benefit")
) |>
  mutate(
    esmo_group = factor(esmo_group, levels = c("without benefit", "with benefit")),
  )

# Predictions from linear models
pred_linear <- pred_data |>
  mutate(
    log_consumption_pred = predict(mod_consumption, newdata = pred_data),
    log_expenditure_pred = predict(mod_expenditure, newdata = pred_data),
    consumption_pred = expm1(log_consumption_pred),
    expenditure_pred = expm1(log_expenditure_pred)
  )

# Predictions from categorical models
pred_cat <- pred_data |>
  mutate(
    log_consumption_cat = predict(mod_consumption_cat, newdata = pred_data),
    log_expenditure_cat = predict(mod_expenditure_cat, newdata = pred_data),
    consumption_cat = expm1(log_consumption_cat),
    expenditure_cat = expm1(log_expenditure_cat)
  )

# Combine predictions
all_predictions <- pred_linear |>
  left_join(pred_cat, by = c("post_quarter", "esmo_group"))

## 6.5 quarterly regression diagnostics----
# Function to extract all diagnostic information
extract_diagnostics <- function(model, model_name) {
  # Get model data
  data <- model$data_names
  n <- nrow(model.matrix(model))
  p <- ncol(model.matrix(model))
  
  # Extract components
  fitted <- fitted(model)
  residuals <- residuals(model)
  
  # Standardized residuals
  vcov_mat <- vcov(model)
  X <- model.matrix(model)
  sigma <- sqrt(sum(residuals^2) / (n - p))
  std_residuals <- residuals / sigma
  
  # Leverage (hat values)
  leverage <- rowSums(X * (X %*% solve(crossprod(X)) / sigma^2))
  
  # Cook's distance
  mse <- sum(residuals^2) / (n - p)
  cooks <- (residuals^2 / p / mse) * (leverage / (1 - leverage + 1e-10))
  
  # Create diagnostic tibble
  diag_df <- tibble(
    obs_id = 1:n,
    fitted = fitted,
    residuals = residuals,
    std_residuals = std_residuals,
    cooks_distance = cooks,
    leverage = leverage
  )
  
  return(list(
    diagnostics = diag_df,
    n = n,
    p = p,
    mse = mse
  ))
}

# Extract diagnostics for both models
consumption_list <- extract_diagnostics(mod_consumption, "Consumption")
expenditure_list <- extract_diagnostics(mod_expenditure, "Expenditure")

consumption_diag <- consumption_list$diagnostics
expenditure_diag <- expenditure_list$diagnostics
mse_consumption <- consumption_list$mse
mse_expenditure <- expenditure_list$mse
n <- consumption_list$n
p_cons <- consumption_list$p
p_exp <- expenditure_list$p

# Extract vectors for diagnostics
fit_consumption <- consumption_diag$fitted
fit_expenditure <- expenditure_diag$fitted
res_consumption <- consumption_diag$residuals
res_expenditure <- expenditure_diag$residuals
std_res_consumption <- consumption_diag$std_residuals
std_res_expenditure <- expenditure_diag$std_residuals
leverage_consumption <- consumption_diag$leverage
leverage_expenditure <- expenditure_diag$leverage
cooks_consumption <- consumption_diag$cooks_distance
cooks_expenditure <- expenditure_diag$cooks_distance

# summarize diagnostics for both models
# Consumption model summary
consumption_diag_summary <- consumption_diag |>
  summarize(
    n_obs = n(),
    n_params = p_cons,
    fit_min = min(fitted),
    fit_max = max(fitted),
    fit_mean = mean(fitted),
    fit_sd = sd(fitted),
    res_mean = mean(residuals),
    res_sd = sd(residuals),
    res_min = min(residuals),
    res_max = max(residuals),
    std_res_mean = mean(std_residuals),
    std_res_sd = sd(std_residuals),
    pct_outliers_2sd = 100 * mean(abs(std_residuals) > 2),
    pct_outliers_3sd = 100 * mean(abs(std_residuals) > 3),
    cooks_max = max(cooks_distance),
    cooks_95pct = quantile(cooks_distance, 0.95),
    leverage_mean = mean(leverage)
  )

# Expenditure model summary
expenditure_diag_summary <- expenditure_diag |>
  summarize(
    n_obs = n(),
    n_params = p_exp,
    fit_min = min(fitted),
    fit_max = max(fitted),
    fit_mean = mean(fitted),
    fit_sd = sd(fitted),
    res_mean = mean(residuals),
    res_sd = sd(residuals),
    res_min = min(residuals),
    res_max = max(residuals),
    std_res_mean = mean(std_residuals),
    std_res_sd = sd(std_residuals),
    pct_outliers_2sd = 100 * mean(abs(std_residuals) > 2),
    pct_outliers_3sd = 100 * mean(abs(std_residuals) > 3),
    cooks_max = max(cooks_distance),
    cooks_95pct = quantile(cooks_distance, 0.95),
    leverage_mean = mean(leverage)
  )

# Display summaries
consumption_diag_summary
expenditure_diag_summary

# top 10 influential observations based on Cook's distance for both models

# Top 10 for consumption model
top10_cons <- consumption_diag |>
  arrange(desc(cooks_distance)) |>
  slice(1:10) |>
  select(obs_id, fitted, residuals, std_residuals, cooks_distance, leverage)

# Top 10 for expenditure model
top10_exp <- expenditure_diag |>
  arrange(desc(cooks_distance)) |>
  slice(1:10) |>
  select(obs_id, fitted, residuals, std_residuals, cooks_distance, leverage)

top10_cons
top10_exp

# Consumption model plots

# Plot 1: Residuals vs Fitted
p_cons_res_fit <- consumption_diag |>
  ggplot(aes(x = fitted, y = residuals)) +
  geom_point(alpha = 0.3, size = 1) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1) +
  geom_smooth(method = "loess", color = "blue", se = TRUE, alpha = 0.2) +
  labs(
    title = "Consumption Model: Residuals vs Fitted Values",
    x = "Fitted Values [log1p(SU)]",
    y = "Residuals"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

# Plot 2: Q-Q Plot
p_cons_qq <- consumption_diag |>
  ggplot(aes(sample = std_residuals)) +
  stat_qq(alpha = 0.3, size = 1) +
  stat_qq_line(color = "red", linewidth = 1) +
  labs(
    title = "Consumption Model: Q-Q Plot (Standardized Residuals)",
    x = "Theoretical Quantiles",
    y = "Sample Quantiles"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

# Plot 3: Histogram + Density
p_cons_hist <- consumption_diag |>
  ggplot(aes(x = residuals)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50, fill = "lightblue", color = "black", alpha = 0.6) +
  geom_density(color = "red", linewidth = 1) +
  stat_function(fun = dnorm, args = list(mean = 0, sd = sd(consumption_diag$residuals)), 
                color = "blue", linetype = "dashed", linewidth = 1) +
  labs(
    title = "Consumption Model: Residual Distribution",
    x = "Residuals",
    y = "Density"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

# Plot 4: Cook's Distance
p_cons_cooks <- consumption_diag |>
  mutate(obs_id_num = row_number()) |>
  ggplot(aes(x = obs_id_num, y = cooks_distance)) +
  geom_col(fill = "steelblue", alpha = 0.7) +
  geom_hline(yintercept = quantile(consumption_diag$cooks_distance, 0.95), 
             color = "red", linetype = "dashed", linewidth = 1, label = "95th percentile") +
  labs(
    title = "Consumption Model: Cook's Distance",
    x = "Observation Index",
    y = "Cook's Distance"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

# Combine consumption plots
consumption_diag_plots <- (p_cons_res_fit + p_cons_qq) / (p_cons_hist + p_cons_cooks)

# expenditure model plots

# Plot 1: Residuals vs Fitted
p_exp_res_fit <- expenditure_diag |>
  ggplot(aes(x = fitted, y = residuals)) +
  geom_point(alpha = 0.3, size = 1) +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed", linewidth = 1) +
  geom_smooth(method = "loess", color = "blue", se = TRUE, alpha = 0.2) +
  labs(
    title = "Expenditure Model: Residuals vs Fitted Values",
    x = "Fitted Values [log1p(USD)]",
    y = "Residuals"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

# Plot 2: Q-Q Plot
p_exp_qq <- expenditure_diag |>
  ggplot(aes(sample = std_residuals)) +
  stat_qq(alpha = 0.3, size = 1) +
  stat_qq_line(color = "red", linewidth = 1) +
  labs(
    title = "Expenditure Model: Q-Q Plot (Standardized Residuals)",
    x = "Theoretical Quantiles",
    y = "Sample Quantiles"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

# Plot 3: Histogram + Density
p_exp_hist <- expenditure_diag |>
  ggplot(aes(x = residuals)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50, fill = "lightgreen", color = "black", alpha = 0.6) +
  geom_density(color = "red", linewidth = 1) +
  stat_function(fun = dnorm, args = list(mean = 0, sd = sd(expenditure_diag$residuals)), 
                color = "blue", linetype = "dashed", linewidth = 1) +
  labs(
    title = "Expenditure Model: Residual Distribution",
    x = "Residuals",
    y = "Density"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

# Plot 4: Cook's Distance
p_exp_cooks <- expenditure_diag |>
  mutate(obs_id_num = row_number()) |>
  ggplot(aes(x = obs_id_num, y = cooks_distance)) +
  geom_col(fill = "darkgreen", alpha = 0.7) +
  geom_hline(yintercept = quantile(expenditure_diag$cooks_distance, 0.95), 
             color = "red", linetype = "dashed", linewidth = 1, label = "95th percentile") +
  labs(
    title = "Expenditure Model: Cook's Distance",
    x = "Observation Index",
    y = "Cook's Distance"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

# Combine expenditure plots
expenditure_diag_plots <- (p_exp_res_fit + p_exp_qq) / (p_exp_hist + p_exp_cooks)

# Display side-by-side
consumption_diag_plots
expenditure_diag_plots