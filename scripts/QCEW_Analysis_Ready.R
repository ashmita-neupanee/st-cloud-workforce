# St. Cloud Workforce Project
# QCEW Analysis-Ready Dataset
# Study period: 2015-2026 Q2
# Data vintage: 2026 Q2

## A. Project settings and references ##

# 1. Load required packages.

library(readr)
library(dplyr)
library(tidyr)
library(readxl)

# 2. Define study period and ownership.

start_year <- 2015
end_year <- 2026
end_quarter <- 2

peer_end_year <- 2025

ownership_code <- 5
size_code_selected <- 0

cpi_base_year <- 2025

stopifnot(dir.exists("data"))

# 3. Define the requested analytic industry scope.

manufacturing_codes <- c(
  "31-33",
  "311", "332", "333",
  "334", "335", "339"
)

information_code <- "51"

telecom_code <- "517"

private_total_code <- "10"

# Official Census BDS-HT definition (NAICS 2017).

bds_ht_codes <- c(
  "3341", "3342", "3344", "3345",
  "3364", "5112", "5182", "5191",
  "5413", "5415", "5417"
)

# Validate the reference scope.

stopifnot(
  length(manufacturing_codes) == 7,
  length(bds_ht_codes) == 11,
  !anyDuplicated(manufacturing_codes),
  !anyDuplicated(bds_ht_codes)
)

# 4. High-tech industry crosswalk.

ht_crosswalk <- data.frame(
  NAICS_2012 = bds_ht_codes,
  NAICS_2017 = bds_ht_codes,
  NAICS_2022 = c(
    "3341", "3342", "3344", "3345",
    "3364", "5132", "5182", "5192",
    "5413", "5415", "5417"
  ),
  Mapping = c(
    rep("Same code", 5),
    "Code change",
    "Same code",
    "Classification break",
    rep("Same code", 3)
  )
)

stopifnot(nrow(ht_crosswalk) == 11)

# 5. Define geographies and study periods.

geo_reference <- data.frame(
  Geography = c(
    "Minnesota_Statewide",
    "St_Cloud_MSA",
    "Benton_County",
    "Stearns_County",
    "Duluth_MSA",
    "Fargo_Moorhead_MSA",
    "Mankato_MSA",
    "Rochester_MSA"
  ),
  Area_Code = c(
    "27000", "C4106", "27009", "27145",
    "C2026", "C2202", "C3186", "C4034"
  ),
  Start_Year = start_year,
  End_Year = c(
    rep(end_year, 4),
    rep(peer_end_year, 4)
  ),
  End_Quarter = c(
    rep(end_quarter, 4),
    rep(4, 4)
  )
)

stopifnot(!anyDuplicated(geo_reference$Area_Code))

# 6. Define MSA county membership.

county_reference <- data.frame(
  MSA = c(
    rep("St_Cloud_MSA", 2),
    rep("Duluth_MSA", 3),
    rep("Fargo_Moorhead_MSA", 2),
    rep("Mankato_MSA", 2),
    rep("Rochester_MSA", 4)
  ),
  County = c(
    "Benton_County",
    "Stearns_County",
    "Carlton_County",
    "St_Louis_County",
    "Douglas_County",
    "Clay_County",
    "Cass_County",
    "Blue_Earth_County",
    "Nicollet_County",
    "Dodge_County",
    "Fillmore_County",
    "Olmsted_County",
    "Wabasha_County"
  ),
  Area_Code = c(
    "27009", "27145",
    "27017", "27137", "55031",
    "27027", "38017",
    "27013", "27103",
    "27039", "27045", "27109", "27157"
  )
)

stopifnot(
  nrow(county_reference) == 13,
  !anyDuplicated(county_reference$Area_Code)
)

# 7. Combine all source geographies.

peer_counties <- county_reference |>
  filter(MSA != "St_Cloud_MSA") |>
  transmute(
    Geography = County,
    Area_Code,
    Start_Year = start_year,
    End_Year = peer_end_year,
    End_Quarter = 4
  )

source_geographies <- bind_rows(
  geo_reference,
  peer_counties
)

stopifnot(
  nrow(source_geographies) ==
    nrow(geo_reference) + nrow(peer_counties),
  !anyDuplicated(source_geographies$Area_Code),
  !anyDuplicated(source_geographies$Geography)
)

## B. Source data import and validation ##

# 8. Build the source file inventory.

source_files <- expand.grid(
  Year = start_year:end_year,
  Geography = source_geographies$Geography,
  stringsAsFactors = FALSE
) |>
  left_join(source_geographies, by = "Geography") |>
  filter(
    Year >= Start_Year,
    Year <= End_Year
  ) |>
  mutate(
    File_Path = file.path(
      "data",
      Year,
      paste0(Year, "_", Geography, "_Quarterly.csv")
    )
  )

# 9. Check that all required files exist.

source_files$Exists <- file.exists(source_files$File_Path)

missing_files <- source_files |>
  filter(!Exists)

if (nrow(missing_files) > 0) {
  print(missing_files$File_Path)
  stop("Required source files are missing.")
}

message("Required source files: ", nrow(source_files))

# 10. Import and validate source data.

source_data <- list()

for (i in 1:nrow(source_files)) {
  
  data <- read_csv(
    source_files$File_Path[i],
    col_types = cols(
      area_fips = col_character(),
      industry_code = col_character(),
      disclosure_code = col_character(),
      .default = col_guess()
    ),
    show_col_types = FALSE
  )
  
  expected_year <- source_files$Year[i]
  expected_area <- source_files$Area_Code[i]
  
  expected_quarters <- 1:4
  
  if (expected_year == source_files$End_Year[i]) {
    expected_quarters <- 1:source_files$End_Quarter[i]
  }
  
  stopifnot(
    nrow(data) > 0,
    all(data$year == expected_year),
    all(data$area_fips == expected_area),
    setequal(data$qtr, expected_quarters)
  )
  
  data$Geography <- source_files$Geography[i]
  
  source_data[[i]] <- data
}

qcew_raw <- bind_rows(source_data)

message("Source files imported: ", length(source_data))

# 11. Select private ownership and all establishment sizes.

qcew_private <- qcew_raw |>
  filter(
    own_code == ownership_code,
    size_code == size_code_selected
  )

stopifnot(
  nrow(qcew_private) > 0,
  all(qcew_private$own_code == ownership_code),
  all(qcew_private$size_code == size_code_selected)
)

# 12. Check for duplicate source records.

duplicate_records <- qcew_private |>
  count(Geography, year, qtr, industry_code) |>
  filter(n > 1)

if (nrow(duplicate_records) > 0) {
  print(duplicate_records)
  stop("Duplicate source records detected.")
}

message("Source data validation: PASS")

## C. Handle disclosure and industry preparation ##

# 13. Identify MSA reporting availability.

qcew_private <- qcew_private |>
  mutate(
    MSA_Detail_Available = case_when(
      startsWith(area_fips, "C") & year > 2025 ~ FALSE,
      startsWith(area_fips, "C") & year == 2025 & qtr >= 3 ~ FALSE,
      TRUE ~ TRUE
    )
  )

# 14. Classify source disclosure codes.

qcew_private <- qcew_private |>
  mutate(
    Source_Status = case_when(
      !MSA_Detail_Available ~ "MSA detail not published",
      is.na(disclosure_code) | disclosure_code == "" ~ "published",
      disclosure_code == "N" ~ "suppressed",
      disclosure_code == "-" ~ "dash-coded",
      TRUE ~ "review"
    )
  )

stopifnot(!any(qcew_private$Source_Status == "review"))

# 15. Validate dash-coded records.

nonzero_establishments <- qcew_private |>
  filter(
    MSA_Detail_Available,
    qtrly_estabs_count > 0
  ) |>
  group_by(Geography, year, industry_code) |>
  summarise(
    Positive_Quarters = n_distinct(qtr),
    .groups = "drop"
  )

dash_review <- qcew_private |>
  filter(Source_Status == "dash-coded") |>
  left_join(
    nonzero_establishments,
    by = c("Geography", "year", "industry_code")
  ) |>
  mutate(
    Validation_Status = case_when(
      qtrly_estabs_count == 0 &
        month1_emplvl == 0 &
        month2_emplvl == 0 &
        month3_emplvl == 0 &
        total_qtrly_wages == 0 &
        Positive_Quarters > 0 ~ "PASS",
      TRUE ~ "REVIEW"
    )
  )

dash_issues <- dash_review |>
  filter(Validation_Status == "REVIEW")

if (nrow(dash_issues) > 0) {
  print(dash_issues)
  stop("Dash-coded records require review.")
}

# 16. Finalize source statuses.

qcew_private <- qcew_private |>
  mutate(
    Source_Status = if_else(
      Source_Status == "dash-coded",
      "no establishments",
      Source_Status
    )
  )

message("Disclosure validation: PASS")

# 17. Prepare employment, wages and establishment values.

qcew_private <- qcew_private |>
  mutate(
    Month1_Employment = case_when(
      Source_Status == "published" ~ month1_emplvl,
      Source_Status == "no establishments" ~ 0,
      TRUE ~ NA_real_
    ),
    
    Month2_Employment = case_when(
      Source_Status == "published" ~ month2_emplvl,
      Source_Status == "no establishments" ~ 0,
      TRUE ~ NA_real_
    ),
    
    Month3_Employment = case_when(
      Source_Status == "published" ~ month3_emplvl,
      Source_Status == "no establishments" ~ 0,
      TRUE ~ NA_real_
    ),
    
    Quarterly_Employment = (
      Month1_Employment +
        Month2_Employment +
        Month3_Employment
    ) / 3,
    
    Quarterly_Wages = case_when(
      Source_Status == "published" ~ total_qtrly_wages,
      Source_Status == "no establishments" ~ 0,
      TRUE ~ NA_real_
    ),
    
    Establishments = case_when(
      Source_Status == "no establishments" ~ 0,
      Source_Status %in% c("published", "suppressed") ~
        qtrly_estabs_count,
      TRUE ~ NA_real_
    )
  )

# 18. Define year-specific industry coverage.

industry_reference <- data.frame()

for (year in start_year:end_year) {
  
  if (year <= 2016) {
    ht_codes <- ht_crosswalk$NAICS_2012
    naics_version <- "NAICS 2012"
  } else if (year <= 2021) {
    ht_codes <- ht_crosswalk$NAICS_2017
    naics_version <- "NAICS 2017"
  } else {
    ht_codes <- ht_crosswalk$NAICS_2022
    naics_version <- "NAICS 2022"
  }
  
  industry_codes <- unique(c(
    manufacturing_codes,
    information_code,
    ht_codes,
    telecom_code,
    private_total_code
  ))
  
  year_reference <- data.frame(
    Year = year,
    NAICS_Code = industry_codes,
    NAICS_Version = naics_version
  )
  
  industry_reference <- bind_rows(
    industry_reference,
    year_reference
  )
}

stopifnot(
  !anyDuplicated(industry_reference[c("Year", "NAICS_Code")])
)

# 19. Build expected industry-quarter combinations.

expected_records <- expand.grid(
  Geography = source_geographies$Geography,
  Year = start_year:end_year,
  Quarter = 1:4,
  stringsAsFactors = FALSE
) |>
  left_join(source_geographies, by = "Geography") |>
  filter(
    Year >= Start_Year,
    Year < End_Year |
      (Year == End_Year & Quarter <= End_Quarter)
  ) |>
  select(Geography, Area_Code, Year, Quarter) |>
  inner_join(
    industry_reference,
    by = "Year",
    relationship = "many-to-many"
  ) |>
  arrange(Geography, Year, Quarter, NAICS_Code)

stopifnot(
  !anyDuplicated(
    expected_records[c(
      "Geography", "Year", "Quarter", "NAICS_Code"
    )]
  )
)

# 20. Match expected records with BLS data.

selected_source <- qcew_private |>
  select(
    Geography,
    Year = year,
    Quarter = qtr,
    NAICS_Code = industry_code,
    Original_Disclosure_Code = disclosure_code,
    Source_Status,
    Establishments,
    Month1_Employment,
    Month2_Employment,
    Month3_Employment,
    Quarterly_Employment,
    Quarterly_Wages
  ) |>
  mutate(Source_Record = TRUE)

industry_data <- expected_records |>
  left_join(
    selected_source,
    by = c("Geography", "Year", "Quarter", "NAICS_Code")
  ) |>
  mutate(
    Source_Record = coalesce(Source_Record, FALSE),
    Source_Status = coalesce(Source_Status, "no record")
  )

# 21. Update MSA reporting availability.

industry_data <- industry_data |>
  mutate(
    MSA_Detail_Available = case_when(
      startsWith(Area_Code, "C") & Year > 2025 ~ FALSE,
      startsWith(Area_Code, "C") & Year == 2025 &
        Quarter >= 3 ~ FALSE,
      TRUE ~ TRUE
    ),
    Source_Status = if_else(
      !MSA_Detail_Available,
      "MSA detail not published",
      Source_Status
    )
  )

# 22. Check statewide industry availability.

statewide_reference <- qcew_private |>
  filter(Geography == "Minnesota_Statewide") |>
  distinct(
    Year = year,
    Quarter = qtr,
    NAICS_Code = industry_code
  ) |>
  mutate(Statewide_Code_Present = TRUE)

industry_data <- industry_data |>
  left_join(
    statewide_reference,
    by = c("Year", "Quarter", "NAICS_Code")
  ) |>
  mutate(
    Statewide_Code_Present = coalesce(
      Statewide_Code_Present, FALSE
    )
  )

stopifnot(
  nrow(industry_data) == nrow(expected_records),
  !anyDuplicated(industry_data[c(
    "Geography", "Year", "Quarter", "NAICS_Code"
  )]),
  !anyNA(industry_data$Source_Status),
  !anyNA(industry_data$Statewide_Code_Present)
)

message("Industry data preparation: PASS")

## D. County-derived MSA calculation ##

# 23. Prepare county records for MSA calculations.

county_data <- industry_data |>
  filter(Geography %in% county_reference$County) |>
  left_join(
    county_reference |>
      select(County, MSA),
    by = c("Geography" = "County")
  )

stopifnot(
  !anyNA(county_data$MSA)
)

# 24. Summarize county coverage and known values.

msa_county_summary <- county_data |>
  group_by(MSA, Year, Quarter, NAICS_Code) |>
  summarise(
    Total_Counties = n(),
    Published_Counties = sum(Source_Status == "published"),
    Suppressed_Counties = sum(Source_Status == "suppressed"),
    No_Establishment_Counties = sum(
      Source_Status == "no establishments"
    ),
    No_Record_Counties = sum(Source_Status == "no record"),
    
    Known_Month1 = sum(Month1_Employment, na.rm = TRUE),
    Known_Month2 = sum(Month2_Employment, na.rm = TRUE),
    Known_Month3 = sum(Month3_Employment, na.rm = TRUE),
    Known_Employment = sum(Quarterly_Employment, na.rm = TRUE),
    Known_Wages = sum(Quarterly_Wages, na.rm = TRUE),
    Known_Establishments = sum(Establishments, na.rm = TRUE),
    
    .groups = "drop"
  )

expected_msa_records <- expected_records |>
  filter(Geography %in% county_reference$MSA)

stopifnot(
  nrow(msa_county_summary) == nrow(expected_msa_records)
)

# 25. Classify county-derived employment.

msa_county_summary <- msa_county_summary |>
  mutate(
    County_Derived_Status = case_when(
      No_Establishment_Counties == Total_Counties ~
        "no establishments",
      
      Published_Counties + No_Establishment_Counties ==
        Total_Counties ~ "complete",
      
      Known_Employment > 0 ~ "lower bound",
      
      Suppressed_Counties > 0 ~ "suppressed",
      
      TRUE ~ "unresolved missing"
    ),
    
    County_Derived_Employment = case_when(
      County_Derived_Status == "complete" ~ Known_Employment,
      County_Derived_Status == "no establishments" ~ 0,
      TRUE ~ NA_real_
    ),
    
    County_Derived_Lower_Bound = case_when(
      County_Derived_Status == "lower bound" ~ Known_Employment,
      TRUE ~ NA_real_
    )
  )

# 26. Identify confirmed zero-employment cases.

msa_source <- industry_data |>
  filter(Geography %in% county_reference$MSA) |>
  select(
    MSA = Geography,
    Year,
    Quarter,
    NAICS_Code,
    MSA_Source_Status = Source_Status,
    Statewide_Code_Present,
    MSA_Detail_Available
  )

msa_county_summary <- msa_county_summary |>
  left_join(
    msa_source,
    by = c("MSA", "Year", "Quarter", "NAICS_Code")
  ) |>
  mutate(
    Confirmed_Zero = 
      No_Record_Counties == Total_Counties &
      MSA_Source_Status == "no record" &
      Statewide_Code_Present &
      MSA_Detail_Available
  )

# 27. Apply the approved zero-employment rule.

msa_county_summary <- msa_county_summary |>
  mutate(
    County_Derived_Status = if_else(
      Confirmed_Zero,
      "no establishments",
      County_Derived_Status
    ),
    
    County_Derived_Employment = if_else(
      Confirmed_Zero,
      0,
      County_Derived_Employment
    ),
    
    Zero_Employment_Flag = case_when(
      County_Derived_Status == "no establishments" ~ TRUE,
      County_Derived_Status == "complete" ~
        County_Derived_Employment == 0,
      TRUE ~ NA
    )
  )

# 28. Prepare monthly MSA employment.

msa_county_summary <- msa_county_summary |>
  mutate(
    County_Month1 = case_when(
      County_Derived_Status == "complete" ~ Known_Month1,
      County_Derived_Status == "no establishments" ~ 0,
      TRUE ~ NA_real_
    ),
    
    County_Month2 = case_when(
      County_Derived_Status == "complete" ~ Known_Month2,
      County_Derived_Status == "no establishments" ~ 0,
      TRUE ~ NA_real_
    ),
    
    County_Month3 = case_when(
      County_Derived_Status == "complete" ~ Known_Month3,
      County_Derived_Status == "no establishments" ~ 0,
      TRUE ~ NA_real_
    ),
    
    Month1_Lower_Bound = if_else(
      County_Derived_Status == "lower bound",
      Known_Month1, NA_real_
    ),
    
    Month2_Lower_Bound = if_else(
      County_Derived_Status == "lower bound",
      Known_Month2, NA_real_
    ),
    
    Month3_Lower_Bound = if_else(
      County_Derived_Status == "lower bound",
      Known_Month3, NA_real_
    )
  )

# 29. Prepare county-derived quarterly wages.

msa_county_summary <- msa_county_summary |>
  mutate(
    County_Wages = case_when(
      County_Derived_Status == "complete" ~ Known_Wages,
      County_Derived_Status == "no establishments" ~ 0,
      TRUE ~ NA_real_
    ),
    
    Wages_Lower_Bound = case_when(
      County_Derived_Status == "lower bound" ~ Known_Wages,
      TRUE ~ NA_real_
    )
  )

# 30. Prepare county-derived establishment counts.

msa_county_summary <- msa_county_summary |>
  mutate(
    Establishment_Status = case_when(
      Confirmed_Zero ~ "no establishments",
      
      No_Establishment_Counties == Total_Counties ~
        "no establishments",
      
      No_Record_Counties == 0 ~ "complete",
      
      Known_Establishments > 0 ~ "lower bound",
      
      TRUE ~ "unresolved missing"
    ),
    
    County_Establishments = case_when(
      Establishment_Status == "complete" ~ Known_Establishments,
      Establishment_Status == "no establishments" ~ 0,
      TRUE ~ NA_real_
    ),
    
    Establishments_Lower_Bound = if_else(
      Establishment_Status == "lower bound",
      Known_Establishments,
      NA_real_
    )
  )

stopifnot(
  nrow(msa_county_summary) == nrow(expected_msa_records),
  !anyNA(msa_county_summary$County_Derived_Status),
  !anyNA(msa_county_summary$Establishment_Status)
)

message("County-derived MSA preparation: PASS")

## E. Published MSA integration ##

# 31. Compare published and county-derived MSA values.

msa_comparison <- msa_county_summary |>
  left_join(
    industry_data |>
      filter(Geography %in% county_reference$MSA) |>
      select(
        MSA = Geography,
        Year,
        Quarter,
        NAICS_Code,
        Published_MSA_Employment = Quarterly_Employment
      ),
    by = c("MSA", "Year", "Quarter", "NAICS_Code")
  ) |>
  mutate(
    Validation_Status = case_when(
      MSA_Source_Status != "published" ~ "not comparable",
      
      County_Derived_Status == "complete" &
        near(County_Derived_Employment,
             Published_MSA_Employment) ~ "PASS",
      
      County_Derived_Status == "lower bound" &
        (County_Derived_Lower_Bound <= Published_MSA_Employment |
           near(County_Derived_Lower_Bound,
                Published_MSA_Employment)) ~ "PASS",
      
      County_Derived_Status %in%
        c("complete", "lower bound", "no establishments") ~
        "REVIEW",
      
      TRUE ~ "not comparable"
    )
  )

msa_comparison_issues <- msa_comparison |>
  filter(Validation_Status == "REVIEW")

if (nrow(msa_comparison_issues) > 0) {
  print(msa_comparison_issues)
  stop("MSA employment discrepancies require review.")
}

# 32. Integrate published and county-derived MSA employment.

msa_integrated <- msa_comparison |>
  mutate(
    Employment_Status = case_when(
      MSA_Source_Status == "published" ~ "complete",
      MSA_Source_Status == "no establishments" ~
        "no establishments",
      TRUE ~ County_Derived_Status
    ),
    
    Employment_Source = case_when(
      MSA_Source_Status %in%
        c("published", "no establishments") ~ "BLS MSA",
      TRUE ~ "County-derived"
    ),
    
    Employment = case_when(
      MSA_Source_Status == "published" ~
        Published_MSA_Employment,
      MSA_Source_Status == "no establishments" ~ 0,
      TRUE ~ County_Derived_Employment
    ),
    
    Employment_Lower_Bound = if_else(
      Employment_Status == "lower bound",
      County_Derived_Lower_Bound,
      NA_real_
    )
  )

stopifnot(
  nrow(msa_integrated) == nrow(expected_msa_records)
)

# 33. Integrate monthly MSA employment.

msa_integrated <- msa_integrated |>
  left_join(
    industry_data |>
      filter(Geography %in% county_reference$MSA) |>
      select(
        MSA = Geography,
        Year,
        Quarter,
        NAICS_Code,
        Published_Month1 = Month1_Employment,
        Published_Month2 = Month2_Employment,
        Published_Month3 = Month3_Employment
      ),
    by = c("MSA", "Year", "Quarter", "NAICS_Code")
  ) |>
  mutate(
    Month1_Employment = if_else(
      Employment_Source == "BLS MSA",
      Published_Month1, County_Month1
    ),
    
    Month2_Employment = if_else(
      Employment_Source == "BLS MSA",
      Published_Month2, County_Month2
    ),
    
    Month3_Employment = if_else(
      Employment_Source == "BLS MSA",
      Published_Month3, County_Month3
    ),
    
    Employment_Month1_Lower_Bound = if_else(
      Employment_Status == "lower bound",
      Month1_Lower_Bound, NA_real_
    ),
    
    Employment_Month2_Lower_Bound = if_else(
      Employment_Status == "lower bound",
      Month2_Lower_Bound, NA_real_
    ),
    
    Employment_Month3_Lower_Bound = if_else(
      Employment_Status == "lower bound",
      Month3_Lower_Bound, NA_real_
    )
  )

stopifnot(
  nrow(msa_integrated) == nrow(expected_msa_records)
)

# 34. Integrate quarterly MSA wages.

msa_integrated <- msa_integrated |>
  left_join(
    industry_data |>
      filter(Geography %in% county_reference$MSA) |>
      select(
        MSA = Geography,
        Year,
        Quarter,
        NAICS_Code,
        Published_MSA_Wages = Quarterly_Wages
      ),
    by = c("MSA", "Year", "Quarter", "NAICS_Code")
  ) |>
  mutate(
    Wage_Status = case_when(
      !is.na(Published_MSA_Wages) &
        MSA_Source_Status == "no establishments" ~
        "no establishments",
      !is.na(Published_MSA_Wages) ~ "complete",
      TRUE ~ County_Derived_Status
    ),
    
    Wage_Source = if_else(
      !is.na(Published_MSA_Wages),
      "BLS MSA", "County-derived"
    ),
    
    Quarterly_Wages = coalesce(
      Published_MSA_Wages, County_Wages
    ),
    
    Quarterly_Wages_Lower_Bound = if_else(
      Wage_Status == "lower bound",
      Wages_Lower_Bound, NA_real_
    )
  )

# 35. Integrate quarterly MSA establishment counts.

msa_integrated <- msa_integrated |>
  left_join(
    industry_data |>
      filter(Geography %in% county_reference$MSA) |>
      select(
        MSA = Geography,
        Year,
        Quarter,
        NAICS_Code,
        Published_MSA_Establishments = Establishments
      ),
    by = c("MSA", "Year", "Quarter", "NAICS_Code")
  ) |>
  mutate(
    Final_Establishment_Status = case_when(
      Published_MSA_Establishments == 0 ~ "no establishments",
      !is.na(Published_MSA_Establishments) ~ "complete",
      TRUE ~ Establishment_Status
    ),
    
    Establishment_Source = if_else(
      !is.na(Published_MSA_Establishments),
      "BLS MSA", "County-derived"
    ),
    
    Establishments = coalesce(
      Published_MSA_Establishments,
      County_Establishments
    ),
    
    Establishment_Lower_Bound = if_else(
      Final_Establishment_Status == "lower bound",
      Establishments_Lower_Bound,
      NA_real_
    )
  )

# 36. Validate integrated employment.

msa_integrated <- msa_integrated |>
  mutate(
    Final_Zero_Employment_Flag = case_when(
      !is.na(Employment) ~ Employment == 0,
      TRUE ~ NA
    )
  )

employment_check <- msa_integrated |>
  filter(!is.na(Employment)) |>
  mutate(
    Validation_Status = if_else(
      near(
        Employment,
        (Month1_Employment +
           Month2_Employment +
           Month3_Employment) / 3
      ),
      "PASS", "REVIEW"
    )
  )

stopifnot(
  nrow(msa_integrated) == nrow(expected_msa_records),
  all(employment_check$Validation_Status == "PASS"),
  !anyNA(msa_integrated$Employment_Status),
  !anyNA(msa_integrated$Wage_Status),
  !anyNA(msa_integrated$Final_Establishment_Status),
  !anyDuplicated(msa_integrated[c(
    "MSA", "Year", "Quarter", "NAICS_Code"
  )])
)

message("MSA integration validation: PASS")

## F. Upper bound calculations ##

# 37. Prepare the NAICS hierarchy.

bound_source <- qcew_private |>
  filter(
    (!grepl("[^0-9]", industry_code) |
       industry_code == "31-33") &
      !startsWith(industry_code, "10")
  ) |>
  mutate(
    NAICS_Level = if_else(
      industry_code == "31-33",
      2, nchar(industry_code)
    ),
    
    Parent_NAICS = case_when(
      NAICS_Level == 3 &
        substr(industry_code, 1, 2) %in%
        c("31", "32", "33") ~ "31-33",
      
      NAICS_Level == 3 ~
        substr(industry_code, 1, 2),
      
      NAICS_Level == 4 ~
        substr(industry_code, 1, 3),
      
      TRUE ~ NA_character_
    )
  ) |>
  filter(NAICS_Level %in% c(2, 3, 4))

# 38. Prepare published parent-industry values.

parent_values <- bound_source |>
  filter(
    Source_Status %in% c("published", "no establishments"),
    NAICS_Level %in% c(2, 3),
    industry_code != "10"
  ) |>
  transmute(
    Geography,
    Year = year,
    Quarter = qtr,
    Parent_NAICS = industry_code,
    Parent_Month1 = Month1_Employment,
    Parent_Month2 = Month2_Employment,
    Parent_Month3 = Month3_Employment,
    Parent_Employment = Quarterly_Employment,
    Parent_Wages = Quarterly_Wages,
    Parent_Establishments = Establishments
  )

# 39. Calculate known sibling totals.

sibling_totals <- bound_source |>
  filter(!is.na(Parent_NAICS)) |>
  group_by(Geography, year, qtr, Parent_NAICS) |>
  summarise(
    Sibling_Month1 = sum(Month1_Employment, na.rm = TRUE),
    Sibling_Month2 = sum(Month2_Employment, na.rm = TRUE),
    Sibling_Month3 = sum(Month3_Employment, na.rm = TRUE),
    Sibling_Employment = sum(Quarterly_Employment, na.rm = TRUE),
    Sibling_Wages = sum(Quarterly_Wages, na.rm = TRUE),
    Sibling_Establishments = sum(Establishments, na.rm = TRUE),
    .groups = "drop"
  ) |>
  rename(
    Year = year,
    Quarter = qtr
  )

# 40. Calculate employment upper bounds.

employment_bounds <- bound_source |>
  filter(
    Source_Status == "suppressed",
    industry_code %in% industry_reference$NAICS_Code,
    !is.na(Parent_NAICS)
  ) |>
  transmute(
    Geography,
    Year = year,
    Quarter = qtr,
    NAICS_Code = industry_code,
    Parent_NAICS
  ) |>
  inner_join(
    parent_values,
    by = c("Geography", "Year", "Quarter", "Parent_NAICS")
  ) |>
  left_join(
    sibling_totals,
    by = c("Geography", "Year", "Quarter", "Parent_NAICS")
  ) |>
  mutate(
    Month1_Upper_Bound = Parent_Month1 - Sibling_Month1,
    Month2_Upper_Bound = Parent_Month2 - Sibling_Month2,
    Month3_Upper_Bound = Parent_Month3 - Sibling_Month3,
    
    Employment_Upper_Bound = (
      Month1_Upper_Bound +
        Month2_Upper_Bound +
        Month3_Upper_Bound
    ) / 3
  )

# 41. Validate employment upper bounds.

employment_bounds <- employment_bounds |>
  mutate(
    Bound_Status = case_when(
      is.na(Month1_Upper_Bound) |
        is.na(Month2_Upper_Bound) |
        is.na(Month3_Upper_Bound) ~ "REVIEW",
      
      Month1_Upper_Bound < 0 |
        Month2_Upper_Bound < 0 |
        Month3_Upper_Bound < 0 ~ "REVIEW",
      
      Month1_Upper_Bound > Parent_Month1 |
        Month2_Upper_Bound > Parent_Month2 |
        Month3_Upper_Bound > Parent_Month3 ~ "REVIEW",
      
      TRUE ~ "PASS"
    )
  )

stopifnot(all(employment_bounds$Bound_Status == "PASS"))

# 42. Calculate quarterly wage upper bounds.

wage_bounds <- employment_bounds |>
  mutate(
    Wages_Upper_Bound = Parent_Wages - Sibling_Wages,
    
    Wage_Bound_Status = case_when(
      is.na(Wages_Upper_Bound) ~ "REVIEW",
      Wages_Upper_Bound < 0 ~ "REVIEW",
      Wages_Upper_Bound > Parent_Wages ~ "REVIEW",
      TRUE ~ "PASS"
    )
  )

stopifnot(all(wage_bounds$Wage_Bound_Status == "PASS"))

# 43. Attach validated upper bounds.

industry_data <- industry_data |>
  left_join(
    wage_bounds |>
      filter(
        Bound_Status == "PASS",
        Wage_Bound_Status == "PASS"
      ) |>
      select(
        Geography,
        Year,
        Quarter,
        NAICS_Code,
        Month1_Upper_Bound,
        Month2_Upper_Bound,
        Month3_Upper_Bound,
        Employment_Upper_Bound,
        Wages_Upper_Bound
      ),
    by = c("Geography", "Year", "Quarter", "NAICS_Code")
  )

stopifnot(nrow(industry_data) == nrow(expected_records))

# 44. Calculate establishment upper bounds.

establishment_bounds <- industry_data |>
  filter(
    is.na(Establishments),
    Source_Status == "no record"
  ) |>
  mutate(
    Parent_NAICS = case_when(
      nchar(NAICS_Code) == 3 &
        substr(NAICS_Code, 1, 2) %in%
        c("31", "32", "33") ~ "31-33",
      
      nchar(NAICS_Code) == 3 ~
        substr(NAICS_Code, 1, 2),
      
      nchar(NAICS_Code) == 4 ~
        substr(NAICS_Code, 1, 3),
      
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(Parent_NAICS)) |>
  inner_join(
    bound_source |>
      filter(!is.na(Establishments)) |>
      transmute(
        Geography,
        Year = year,
        Quarter = qtr,
        Parent_NAICS = industry_code,
        Parent_Establishments = Establishments
      ),
    by = c("Geography", "Year", "Quarter", "Parent_NAICS")
  ) |>
  left_join(
    sibling_totals |>
      select(
        Geography, Year, Quarter,
        Parent_NAICS, Sibling_Establishments
      ),
    by = c("Geography", "Year", "Quarter", "Parent_NAICS")
  ) |>
  mutate(
    Establishments_Upper_Bound =
      Parent_Establishments -
      coalesce(Sibling_Establishments, 0),
    
    Bound_Status = case_when(
      Establishments_Upper_Bound < 0 ~ "REVIEW",
      Establishments_Upper_Bound >
        Parent_Establishments ~ "REVIEW",
      TRUE ~ "PASS"
    )
  )

stopifnot(all(establishment_bounds$Bound_Status == "PASS"))

# 45. Attach establishment upper bounds.

industry_data <- industry_data |>
  left_join(
    establishment_bounds |>
      filter(Bound_Status == "PASS") |>
      select(
        Geography,
        Year,
        Quarter,
        NAICS_Code,
        Establishments_Upper_Bound
      ),
    by = c("Geography", "Year", "Quarter", "NAICS_Code")
  )

stopifnot(
  nrow(industry_data) == nrow(expected_records),
  !anyDuplicated(industry_data[c(
    "Geography", "Year", "Quarter", "NAICS_Code"
  )])
)

message("Immediate-parent upper bound validation: PASS")

# 46. Prepare broader-parent relationships.

broader_parent_reference <- industry_reference |>
  distinct(NAICS_Code) |>
  filter(nchar(NAICS_Code) == 4) |>
  mutate(
    Immediate_Parent = substr(NAICS_Code, 1, 3),
    
    Broader_Parent = case_when(
      substr(NAICS_Code, 1, 2) %in%
        c("31", "32", "33") ~ "31-33",
      TRUE ~ substr(NAICS_Code, 1, 2)
    )
  )

# 47. Prepare broader-parent totals.

broader_parent_values <- bound_source |>
  filter(
    industry_code %in%
      broader_parent_reference$Broader_Parent
  ) |>
  transmute(
    Geography,
    Year = year,
    Quarter = qtr,
    Broader_Parent = industry_code,
    Broader_Month1 = Month1_Employment,
    Broader_Month2 = Month2_Employment,
    Broader_Month3 = Month3_Employment,
    Broader_Wages = Quarterly_Wages,
    Broader_Establishments = Establishments
  )

# 48. Calculate known broader-parent contributions.

broader_sibling_totals <- bound_source |>
  filter(
    NAICS_Level == 3,
    Parent_NAICS %in%
      broader_parent_reference$Broader_Parent
  ) |>
  group_by(Geography, year, qtr, Parent_NAICS) |>
  summarise(
    Known_Month1 = sum(Month1_Employment, na.rm = TRUE),
    Known_Month2 = sum(Month2_Employment, na.rm = TRUE),
    Known_Month3 = sum(Month3_Employment, na.rm = TRUE),
    Known_Wages = sum(Quarterly_Wages, na.rm = TRUE),
    Known_Establishments = sum(Establishments, na.rm = TRUE),
    .groups = "drop"
  ) |>
  rename(
    Year = year,
    Quarter = qtr,
    Broader_Parent = Parent_NAICS
  )

# 49. Prepare immediate-parent contributions.

immediate_parent_values <- bound_source |>
  filter(
    NAICS_Level == 3,
    industry_code %in%
      broader_parent_reference$Immediate_Parent
  ) |>
  transmute(
    Geography,
    Year = year,
    Quarter = qtr,
    Immediate_Parent = industry_code,
    Immediate_Month1 = Month1_Employment,
    Immediate_Month2 = Month2_Employment,
    Immediate_Month3 = Month3_Employment,
    Immediate_Wages = Quarterly_Wages,
    Immediate_Establishments = Establishments
  )

# 50. Calculate broader-parent employment bounds.

broader_employment_bounds <- industry_data |>
  filter(
    is.na(Quarterly_Employment),
    is.na(Employment_Upper_Bound),
    Source_Status %in% c("suppressed", "no record")
  ) |>
  inner_join(
    broader_parent_reference,
    by = "NAICS_Code"
  ) |>
  inner_join(
    broader_parent_values,
    by = c("Geography", "Year", "Quarter", "Broader_Parent")
  ) |>
  left_join(
    broader_sibling_totals,
    by = c("Geography", "Year", "Quarter", "Broader_Parent")
  ) |>
  left_join(
    immediate_parent_values,
    by = c("Geography", "Year", "Quarter", "Immediate_Parent")
  ) |>
  filter(
    !is.na(Broader_Month1),
    !is.na(Broader_Month2),
    !is.na(Broader_Month3)
  ) |>
  mutate(
    Broader_Month1_Upper_Bound =
      Broader_Month1 - coalesce(Known_Month1, 0) +
      coalesce(Immediate_Month1, 0),
    
    Broader_Month2_Upper_Bound =
      Broader_Month2 - coalesce(Known_Month2, 0) +
      coalesce(Immediate_Month2, 0),
    
    Broader_Month3_Upper_Bound =
      Broader_Month3 - coalesce(Known_Month3, 0) +
      coalesce(Immediate_Month3, 0),
    
    Broader_Employment_Upper_Bound = (
      Broader_Month1_Upper_Bound +
        Broader_Month2_Upper_Bound +
        Broader_Month3_Upper_Bound
    ) / 3
  )

# 51. Validate broader-parent employment bounds.

broader_employment_bounds <- broader_employment_bounds |>
  mutate(
    Bound_Status = case_when(
      Broader_Month1_Upper_Bound < 0 |
        Broader_Month2_Upper_Bound < 0 |
        Broader_Month3_Upper_Bound < 0 ~ "REVIEW",
      
      Broader_Month1_Upper_Bound > Broader_Month1 |
        Broader_Month2_Upper_Bound > Broader_Month2 |
        Broader_Month3_Upper_Bound > Broader_Month3 ~ "REVIEW",
      
      TRUE ~ "PASS"
    )
  )

stopifnot(all(broader_employment_bounds$Bound_Status == "PASS"))

# 52. Calculate broader-parent wage bounds.

broader_wage_bounds <- broader_employment_bounds |>
  mutate(
    Broader_Wages_Upper_Bound =
      Broader_Wages - coalesce(Known_Wages, 0) +
      coalesce(Immediate_Wages, 0),
    
    Wage_Bound_Status = case_when(
      is.na(Broader_Wages_Upper_Bound) ~ "REVIEW",
      Broader_Wages_Upper_Bound < 0 ~ "REVIEW",
      Broader_Wages_Upper_Bound > Broader_Wages ~ "REVIEW",
      TRUE ~ "PASS"
    )
  )

stopifnot(all(broader_wage_bounds$Wage_Bound_Status == "PASS"))

# 53. Attach broader-parent employment and wage bounds.

industry_data <- industry_data |>
  left_join(
    broader_wage_bounds |>
      filter(
        Bound_Status == "PASS",
        Wage_Bound_Status == "PASS"
      ) |>
      select(
        Geography,
        Year,
        Quarter,
        NAICS_Code,
        Broader_Month1_Upper_Bound,
        Broader_Month2_Upper_Bound,
        Broader_Month3_Upper_Bound,
        Broader_Employment_Upper_Bound,
        Broader_Wages_Upper_Bound
      ),
    by = c("Geography", "Year", "Quarter", "NAICS_Code")
  ) |>
  mutate(
    Month1_Upper_Bound = coalesce(
      Month1_Upper_Bound, Broader_Month1_Upper_Bound
    ),
    
    Month2_Upper_Bound = coalesce(
      Month2_Upper_Bound, Broader_Month2_Upper_Bound
    ),
    
    Month3_Upper_Bound = coalesce(
      Month3_Upper_Bound, Broader_Month3_Upper_Bound
    ),
    
    Employment_Upper_Bound = coalesce(
      Employment_Upper_Bound,
      Broader_Employment_Upper_Bound
    ),
    
    Wages_Upper_Bound = coalesce(
      Wages_Upper_Bound, Broader_Wages_Upper_Bound
    )
  )

stopifnot(nrow(industry_data) == nrow(expected_records))

# 54. Calculate broader-parent establishment bounds.

broader_establishment_bounds <- industry_data |>
  filter(
    is.na(Establishments),
    is.na(Establishments_Upper_Bound),
    Source_Status == "no record"
  ) |>
  inner_join(
    broader_parent_reference,
    by = "NAICS_Code"
  ) |>
  inner_join(
    broader_parent_values,
    by = c("Geography", "Year", "Quarter", "Broader_Parent")
  ) |>
  left_join(
    broader_sibling_totals,
    by = c("Geography", "Year", "Quarter", "Broader_Parent")
  ) |>
  left_join(
    immediate_parent_values,
    by = c("Geography", "Year", "Quarter", "Immediate_Parent")
  ) |>
  filter(!is.na(Broader_Establishments)) |>
  mutate(
    Broader_Establishments_Upper_Bound =
      Broader_Establishments -
      coalesce(Known_Establishments, 0) +
      coalesce(Immediate_Establishments, 0),
    
    Bound_Status = case_when(
      Broader_Establishments_Upper_Bound < 0 ~ "REVIEW",
      
      Broader_Establishments_Upper_Bound >
        Broader_Establishments ~ "REVIEW",
      
      TRUE ~ "PASS"
    )
  )

stopifnot(all(broader_establishment_bounds$Bound_Status == "PASS"))

# 55. Attach broader-parent establishment bounds.

industry_data <- industry_data |>
  left_join(
    broader_establishment_bounds |>
      filter(Bound_Status == "PASS") |>
      select(
        Geography,
        Year,
        Quarter,
        NAICS_Code,
        Broader_Establishments_Upper_Bound
      ),
    by = c("Geography", "Year", "Quarter", "NAICS_Code")
  ) |>
  mutate(
    Establishments_Upper_Bound = coalesce(
      Establishments_Upper_Bound,
      Broader_Establishments_Upper_Bound
    )
  )

stopifnot(nrow(industry_data) == nrow(expected_records))

message("Broader-parent upper bound validation: PASS")

# 56. Refresh county ceilings with broader-parent bounds.

county_data <- industry_data |>
  filter(Geography %in% county_reference$County) |>
  left_join(
    county_reference |>
      select(County, MSA),
    by = c("Geography" = "County")
  ) |>
  mutate(
    Month1_Ceiling = coalesce(
      Month1_Employment, Month1_Upper_Bound
    ),
    
    Month2_Ceiling = coalesce(
      Month2_Employment, Month2_Upper_Bound
    ),
    
    Month3_Ceiling = coalesce(
      Month3_Employment, Month3_Upper_Bound
    ),
    
    Employment_Ceiling = coalesce(
      Quarterly_Employment, Employment_Upper_Bound
    ),
    
    Wages_Ceiling = coalesce(
      Quarterly_Wages, Wages_Upper_Bound
    ),
    
    Establishments_Ceiling = coalesce(
      Establishments, Establishments_Upper_Bound
    )
  )

stopifnot(
  nrow(county_data) == sum(
    expected_records$Geography %in% county_reference$County
  ),
  !anyNA(county_data$MSA)
)

# 57. Refresh county-derived MSA ceilings.

msa_county_ceilings <- county_data |>
  group_by(MSA, Year, Quarter, NAICS_Code) |>
  summarise(
    County_Month1_Ceiling = sum(Month1_Ceiling),
    County_Month2_Ceiling = sum(Month2_Ceiling),
    County_Month3_Ceiling = sum(Month3_Ceiling),
    County_Employment_Ceiling = sum(Employment_Ceiling),
    County_Wages_Ceiling = sum(Wages_Ceiling),
    County_Establishments_Ceiling = sum(
      Establishments_Ceiling
    ),
    .groups = "drop"
  )

stopifnot(
  nrow(msa_county_ceilings) == nrow(expected_msa_records)
)

# 58. Update integrated MSA upper bounds.

msa_integrated <- msa_integrated |>
  left_join(
    msa_county_ceilings,
    by = c("MSA", "Year", "Quarter", "NAICS_Code")
  ) |>
  mutate(
    County_Month1_Upper_Bound = if_else(
      is.na(Month1_Employment),
      County_Month1_Ceiling, NA_real_
    ),
    
    County_Month2_Upper_Bound = if_else(
      is.na(Month2_Employment),
      County_Month2_Ceiling, NA_real_
    ),
    
    County_Month3_Upper_Bound = if_else(
      is.na(Month3_Employment),
      County_Month3_Ceiling, NA_real_
    ),
    
    County_Employment_Upper_Bound = if_else(
      is.na(Employment),
      County_Employment_Ceiling, NA_real_
    ),
    
    County_Wages_Upper_Bound = if_else(
      is.na(Quarterly_Wages),
      County_Wages_Ceiling, NA_real_
    ),
    
    County_Establishments_Upper_Bound = if_else(
      is.na(Establishments),
      County_Establishments_Ceiling, NA_real_
    )
  )

# 59. Refresh direct MSA upper bounds.

msa_integrated <- msa_integrated |>
  left_join(
    industry_data |>
      filter(Geography %in% county_reference$MSA) |>
      select(
        MSA = Geography,
        Year,
        Quarter,
        NAICS_Code,
        Direct_Month1_Upper_Bound = Month1_Upper_Bound,
        Direct_Month2_Upper_Bound = Month2_Upper_Bound,
        Direct_Month3_Upper_Bound = Month3_Upper_Bound,
        Direct_Employment_Upper_Bound = Employment_Upper_Bound,
        Direct_Wages_Upper_Bound = Wages_Upper_Bound,
        Direct_Establishments_Upper_Bound = Establishments_Upper_Bound
      ),
    by = c("MSA", "Year", "Quarter", "NAICS_Code")
  )

stopifnot(
  nrow(msa_integrated) == nrow(expected_msa_records)
)

# 60. Finalize integrated MSA upper bounds.

msa_integrated <- msa_integrated |>
  mutate(
    Month1_Upper_Bound = if_else(
      is.na(Month1_Employment),
      pmin(Direct_Month1_Upper_Bound,
           County_Month1_Upper_Bound, na.rm = TRUE),
      NA_real_
    ),
    
    Month2_Upper_Bound = if_else(
      is.na(Month2_Employment),
      pmin(Direct_Month2_Upper_Bound,
           County_Month2_Upper_Bound, na.rm = TRUE),
      NA_real_
    ),
    
    Month3_Upper_Bound = if_else(
      is.na(Month3_Employment),
      pmin(Direct_Month3_Upper_Bound,
           County_Month3_Upper_Bound, na.rm = TRUE),
      NA_real_
    ),
    
    Employment_Upper_Bound = (
      Month1_Upper_Bound +
        Month2_Upper_Bound +
        Month3_Upper_Bound
    ) / 3,
    
    Wages_Upper_Bound = if_else(
      is.na(Quarterly_Wages),
      pmin(Direct_Wages_Upper_Bound,
           County_Wages_Upper_Bound, na.rm = TRUE),
      NA_real_
    ),
    
    Establishments_Upper_Bound = if_else(
      is.na(Establishments),
      pmin(Direct_Establishments_Upper_Bound,
           County_Establishments_Upper_Bound, na.rm = TRUE),
      NA_real_
    )
  )

# 61. Validate lower and upper bounds.

bound_validation <- msa_integrated |>
  mutate(
    Employment_Bound_Check =
      (is.na(Employment_Lower_Bound) |
         is.na(Employment_Upper_Bound) |
         Employment_Upper_Bound + 0.000001 >=
         Employment_Lower_Bound) &
      (is.na(Employment_Month1_Lower_Bound) |
         is.na(Month1_Upper_Bound) |
         Month1_Upper_Bound >= Employment_Month1_Lower_Bound) &
      (is.na(Employment_Month2_Lower_Bound) |
         is.na(Month2_Upper_Bound) |
         Month2_Upper_Bound >= Employment_Month2_Lower_Bound) &
      (is.na(Employment_Month3_Lower_Bound) |
         is.na(Month3_Upper_Bound) |
         Month3_Upper_Bound >= Employment_Month3_Lower_Bound),
    
    Wage_Bound_Check =
      is.na(Quarterly_Wages_Lower_Bound) |
      is.na(Wages_Upper_Bound) |
      Wages_Upper_Bound >= Quarterly_Wages_Lower_Bound,
    
    Establishment_Bound_Check =
      is.na(Establishment_Lower_Bound) |
      is.na(Establishments_Upper_Bound) |
      Establishments_Upper_Bound >= Establishment_Lower_Bound
  )

stopifnot(
  all(bound_validation$Employment_Bound_Check),
  all(bound_validation$Wage_Bound_Check),
  all(bound_validation$Establishment_Bound_Check)
)

message("Final MSA upper bound validation: PASS")

## G. High-tech aggregate calculations ##

# 62. Identify high-tech industry components.

ht_reference <- industry_reference |>
  filter(
    NAICS_Code %in% c(
      ht_crosswalk$NAICS_2012,
      ht_crosswalk$NAICS_2017,
      ht_crosswalk$NAICS_2022,
      telecom_code
    )
  ) |>
  mutate(
    High_Tech = NAICS_Code != telecom_code,
    High_Tech_Plus_Telecom = TRUE
  )

ht_component_check <- ht_reference |>
  group_by(Year) |>
  summarise(
    High_Tech_Codes = sum(High_Tech),
    High_Tech_Plus_Telecom_Codes = sum(
      High_Tech_Plus_Telecom
    ),
    .groups = "drop"
  )

stopifnot(
  all(ht_component_check$High_Tech_Codes ==
        length(bds_ht_codes)),
  all(ht_component_check$High_Tech_Plus_Telecom_Codes ==
        length(bds_ht_codes) + 1)
)

# 63. Prepare a common dataset for all geographies.

msa_analysis <- msa_integrated |>
  transmute(
    Geography = MSA,
    Year,
    Quarter,
    NAICS_Code,
    Month1_Employment,
    Month2_Employment,
    Month3_Employment,
    Employment_Month1_Lower_Bound,
    Employment_Month2_Lower_Bound,
    Employment_Month3_Lower_Bound,
    Month1_Upper_Bound,
    Month2_Upper_Bound,
    Month3_Upper_Bound,
    Quarterly_Wages,
    Quarterly_Wages_Lower_Bound,
    Wages_Upper_Bound,
    Establishments,
    Establishment_Lower_Bound,
    Establishments_Upper_Bound
  )

local_analysis <- industry_data |>
  filter(!Geography %in% county_reference$MSA) |>
  transmute(
    Geography,
    Year,
    Quarter,
    NAICS_Code,
    Month1_Employment,
    Month2_Employment,
    Month3_Employment,
    Employment_Month1_Lower_Bound = NA_real_,
    Employment_Month2_Lower_Bound = NA_real_,
    Employment_Month3_Lower_Bound = NA_real_,
    Month1_Upper_Bound,
    Month2_Upper_Bound,
    Month3_Upper_Bound,
    Quarterly_Wages,
    Quarterly_Wages_Lower_Bound = NA_real_,
    Wages_Upper_Bound,
    Establishments,
    Establishment_Lower_Bound = NA_real_,
    Establishments_Upper_Bound
  )

combined_analysis <- bind_rows(
  msa_analysis,
  local_analysis
)

stopifnot(
  nrow(combined_analysis) == nrow(expected_records),
  !anyDuplicated(combined_analysis[c(
    "Geography", "Year", "Quarter", "NAICS_Code"
  )])
)

# 64. Prepare high-tech components for all geographies.

ht_components <- combined_analysis |>
  inner_join(
    ht_reference |>
      select(
        Year,
        NAICS_Code,
        High_Tech,
        High_Tech_Plus_Telecom
      ),
    by = c("Year", "NAICS_Code")
  )

stopifnot(
  !anyDuplicated(ht_components[c(
    "Geography", "Year", "Quarter", "NAICS_Code"
  )])
)

# 65. Calculate high-tech employment for all geographies.

expected_geo_quarters <- expected_records |>
  distinct(Geography, Year, Quarter)

expected_aggregate_records <- nrow(expected_geo_quarters)

ht_employment <- ht_components |>
  filter(High_Tech) |>
  group_by(Geography, Year, Quarter) |>
  summarise(
    Total_Components = n(),
    Complete_Components = sum(!is.na(Month1_Employment)),
    Lower_Bound_Components = sum(
      !is.na(Employment_Month1_Lower_Bound)
    ),
    
    Complete_Month1_Sum = sum(
      Month1_Employment, na.rm = TRUE
    ),
    Complete_Month2_Sum = sum(
      Month2_Employment, na.rm = TRUE
    ),
    Complete_Month3_Sum = sum(
      Month3_Employment, na.rm = TRUE
    ),
    
    Lower_Bound_Month1_Sum = sum(
      Employment_Month1_Lower_Bound, na.rm = TRUE
    ),
    Lower_Bound_Month2_Sum = sum(
      Employment_Month2_Lower_Bound, na.rm = TRUE
    ),
    Lower_Bound_Month3_Sum = sum(
      Employment_Month3_Lower_Bound, na.rm = TRUE
    ),
    
    Month1_Upper_Bound = sum(
      coalesce(Month1_Employment, Month1_Upper_Bound)
    ),
    Month2_Upper_Bound = sum(
      coalesce(Month2_Employment, Month2_Upper_Bound)
    ),
    Month3_Upper_Bound = sum(
      coalesce(Month3_Employment, Month3_Upper_Bound)
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    Employment_Status = case_when(
      Complete_Components == Total_Components ~ "complete",
      Complete_Components > 0 |
        Lower_Bound_Components > 0 ~ "partial coverage",
      TRUE ~ "unavailable"
    ),
    
    Month1_Employment = if_else(
      Employment_Status == "complete",
      Complete_Month1_Sum, NA_real_
    ),
    Month2_Employment = if_else(
      Employment_Status == "complete",
      Complete_Month2_Sum, NA_real_
    ),
    Month3_Employment = if_else(
      Employment_Status == "complete",
      Complete_Month3_Sum, NA_real_
    )
  )

stopifnot(
  nrow(ht_employment) == expected_aggregate_records,
  all(ht_employment$Total_Components == length(bds_ht_codes))
)

# 66. Calculate high-tech wages for all geographies.

ht_wages <- ht_components |>
  filter(High_Tech) |>
  group_by(Geography, Year, Quarter) |>
  summarise(
    Total_Components = n(),
    
    Complete_Components = sum(!is.na(Quarterly_Wages)),
    
    Lower_Bound_Components = sum(
      !is.na(Quarterly_Wages_Lower_Bound)
    ),
    
    Complete_Wages_Sum = sum(
      Quarterly_Wages, na.rm = TRUE
    ),
    
    Lower_Bound_Wages_Sum = sum(
      Quarterly_Wages_Lower_Bound, na.rm = TRUE
    ),
    
    Wages_Upper_Bound = sum(
      coalesce(Quarterly_Wages, Wages_Upper_Bound)
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    Wage_Status = case_when(
      Complete_Components == Total_Components ~ "complete",
      Complete_Components > 0 |
        Lower_Bound_Components > 0 ~ "partial coverage",
      TRUE ~ "unavailable"
    ),
    
    Quarterly_Wages = if_else(
      Wage_Status == "complete",
      Complete_Wages_Sum, NA_real_
    ),
    
    Wages_Upper_Bound = if_else(
      Wage_Status == "complete",
      NA_real_, Wages_Upper_Bound
    )
  )

stopifnot(
  nrow(ht_wages) == expected_aggregate_records,
  all(ht_wages$Total_Components == length(bds_ht_codes))
)

# 67. Calculate high-tech establishments for all geographies.

ht_establishments <- ht_components |>
  filter(High_Tech) |>
  group_by(Geography, Year, Quarter) |>
  summarise(
    Total_Components = n(),
    
    Complete_Components = sum(!is.na(Establishments)),
    
    Lower_Bound_Components = sum(
      !is.na(Establishment_Lower_Bound)
    ),
    
    Complete_Establishments_Sum = sum(
      Establishments, na.rm = TRUE
    ),
    
    Lower_Bound_Establishments_Sum = sum(
      Establishment_Lower_Bound, na.rm = TRUE
    ),
    
    Establishments_Upper_Bound = sum(
      coalesce(Establishments, Establishments_Upper_Bound)
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    Establishment_Status = case_when(
      Complete_Components == Total_Components ~ "complete",
      Complete_Components > 0 |
        Lower_Bound_Components > 0 ~ "partial coverage",
      TRUE ~ "unavailable"
    ),
    
    Establishments = if_else(
      Establishment_Status == "complete",
      Complete_Establishments_Sum, NA_real_
    ),
    
    Establishments_Upper_Bound = if_else(
      Establishment_Status == "complete",
      NA_real_, Establishments_Upper_Bound
    )
  )

stopifnot(
  nrow(ht_establishments) == expected_aggregate_records,
  all(ht_establishments$Total_Components == length(bds_ht_codes))
)

# 68. Calculate high-tech-plus-telecom employment.

ht_telecom_employment <- ht_components |>
  filter(High_Tech_Plus_Telecom) |>
  group_by(Geography, Year, Quarter) |>
  summarise(
    Total_Components = n(),
    Complete_Components = sum(!is.na(Month1_Employment)),
    Lower_Bound_Components = sum(
      !is.na(Employment_Month1_Lower_Bound)
    ),
    
    Complete_Month1_Sum = sum(
      Month1_Employment, na.rm = TRUE
    ),
    Complete_Month2_Sum = sum(
      Month2_Employment, na.rm = TRUE
    ),
    Complete_Month3_Sum = sum(
      Month3_Employment, na.rm = TRUE
    ),
    
    Lower_Bound_Month1_Sum = sum(
      Employment_Month1_Lower_Bound, na.rm = TRUE
    ),
    Lower_Bound_Month2_Sum = sum(
      Employment_Month2_Lower_Bound, na.rm = TRUE
    ),
    Lower_Bound_Month3_Sum = sum(
      Employment_Month3_Lower_Bound, na.rm = TRUE
    ),
    
    Month1_Upper_Bound = sum(
      coalesce(Month1_Employment, Month1_Upper_Bound)
    ),
    Month2_Upper_Bound = sum(
      coalesce(Month2_Employment, Month2_Upper_Bound)
    ),
    Month3_Upper_Bound = sum(
      coalesce(Month3_Employment, Month3_Upper_Bound)
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    Employment_Status = case_when(
      Complete_Components == Total_Components ~ "complete",
      Complete_Components > 0 |
        Lower_Bound_Components > 0 ~ "partial coverage",
      TRUE ~ "unavailable"
    ),
    
    Month1_Employment = if_else(
      Employment_Status == "complete",
      Complete_Month1_Sum, NA_real_
    ),
    Month2_Employment = if_else(
      Employment_Status == "complete",
      Complete_Month2_Sum, NA_real_
    ),
    Month3_Employment = if_else(
      Employment_Status == "complete",
      Complete_Month3_Sum, NA_real_
    )
  )

stopifnot(
  nrow(ht_telecom_employment) == expected_aggregate_records,
  all(ht_telecom_employment$Total_Components ==
        length(bds_ht_codes) + 1)
)

# 69. Calculate high-tech-plus-telecom wages.

ht_telecom_wages <- ht_components |>
  filter(High_Tech_Plus_Telecom) |>
  group_by(Geography, Year, Quarter) |>
  summarise(
    Total_Components = n(),
    
    Complete_Components = sum(!is.na(Quarterly_Wages)),
    
    Lower_Bound_Components = sum(
      !is.na(Quarterly_Wages_Lower_Bound)
    ),
    
    Complete_Wages_Sum = sum(
      Quarterly_Wages, na.rm = TRUE
    ),
    
    Lower_Bound_Wages_Sum = sum(
      Quarterly_Wages_Lower_Bound, na.rm = TRUE
    ),
    
    Wages_Upper_Bound = sum(
      coalesce(Quarterly_Wages, Wages_Upper_Bound)
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    Wage_Status = case_when(
      Complete_Components == Total_Components ~ "complete",
      Complete_Components > 0 |
        Lower_Bound_Components > 0 ~ "partial coverage",
      TRUE ~ "unavailable"
    ),
    
    Quarterly_Wages = if_else(
      Wage_Status == "complete",
      Complete_Wages_Sum, NA_real_
    ),
    
    Wages_Upper_Bound = if_else(
      Wage_Status == "complete",
      NA_real_, Wages_Upper_Bound
    )
  )

stopifnot(
  nrow(ht_telecom_wages) == expected_aggregate_records,
  all(ht_telecom_wages$Total_Components ==
        length(bds_ht_codes) + 1)
)

# 70. Calculate high-tech-plus-telecom establishments.

ht_telecom_establishments <- ht_components |>
  filter(High_Tech_Plus_Telecom) |>
  group_by(Geography, Year, Quarter) |>
  summarise(
    Total_Components = n(),
    
    Complete_Components = sum(!is.na(Establishments)),
    
    Lower_Bound_Components = sum(
      !is.na(Establishment_Lower_Bound)
    ),
    
    Complete_Establishments_Sum = sum(
      Establishments, na.rm = TRUE
    ),
    
    Lower_Bound_Establishments_Sum = sum(
      Establishment_Lower_Bound, na.rm = TRUE
    ),
    
    Establishments_Upper_Bound = sum(
      coalesce(Establishments, Establishments_Upper_Bound)
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    Establishment_Status = case_when(
      Complete_Components == Total_Components ~ "complete",
      Complete_Components > 0 |
        Lower_Bound_Components > 0 ~ "partial coverage",
      TRUE ~ "unavailable"
    ),
    
    Establishments = if_else(
      Establishment_Status == "complete",
      Complete_Establishments_Sum, NA_real_
    ),
    
    Establishments_Upper_Bound = if_else(
      Establishment_Status == "complete",
      NA_real_, Establishments_Upper_Bound
    )
  )

stopifnot(
  nrow(ht_telecom_establishments) == expected_aggregate_records,
  all(ht_telecom_establishments$Total_Components ==
        length(bds_ht_codes) + 1)
)

# 71. Combine high-tech aggregate tables.

ht_aggregates <- ht_employment |>
  rename(
    Employment_Complete_Components = Complete_Components,
    Employment_Lower_Bound_Components = Lower_Bound_Components
  ) |>
  left_join(
    ht_wages |>
      select(-Total_Components) |>
      rename(
        Wage_Complete_Components = Complete_Components,
        Wage_Lower_Bound_Components = Lower_Bound_Components
      ),
    by = c("Geography", "Year", "Quarter")
  ) |>
  left_join(
    ht_establishments |>
      select(-Total_Components) |>
      rename(
        Establishment_Complete_Components = Complete_Components,
        Establishment_Lower_Bound_Components = Lower_Bound_Components
      ),
    by = c("Geography", "Year", "Quarter")
  ) |>
  mutate(Industry_Group = "High-tech")

ht_telecom_aggregates <- ht_telecom_employment |>
  rename(
    Employment_Complete_Components = Complete_Components,
    Employment_Lower_Bound_Components = Lower_Bound_Components
  ) |>
  left_join(
    ht_telecom_wages |>
      select(-Total_Components) |>
      rename(
        Wage_Complete_Components = Complete_Components,
        Wage_Lower_Bound_Components = Lower_Bound_Components
      ),
    by = c("Geography", "Year", "Quarter")
  ) |>
  left_join(
    ht_telecom_establishments |>
      select(-Total_Components) |>
      rename(
        Establishment_Complete_Components = Complete_Components,
        Establishment_Lower_Bound_Components = Lower_Bound_Components
      ),
    by = c("Geography", "Year", "Quarter")
  ) |>
  mutate(Industry_Group = "High-tech plus telecom")

technology_aggregates <- bind_rows(
  ht_aggregates,
  ht_telecom_aggregates
)

stopifnot(
  nrow(technology_aggregates) == expected_aggregate_records * 2,
  !anyDuplicated(technology_aggregates[c(
    "Geography", "Year", "Quarter", "Industry_Group"
  )])
)

# 72. Standardize aggregate industry codes.

technology_aggregates <- technology_aggregates |>
  mutate(
    NAICS_Code = case_when(
      Industry_Group == "High-tech" ~ "HT",
      Industry_Group == "High-tech plus telecom" ~ "HT_PLUS_517"
    ),
    
    NAICS_Version = case_when(
      Year <= 2016 ~ "NAICS 2012",
      Year <= 2021 ~ "NAICS 2017",
      TRUE ~ "NAICS 2022"
    )
  )

stopifnot(
  !anyNA(technology_aggregates$NAICS_Code)
)

# 73. Restore individual industry statuses and sources.

industry_status <- bind_rows(
  msa_integrated |>
    transmute(
      Geography = MSA,
      Year,
      Quarter,
      NAICS_Code,
      Employment_Status,
      Wage_Status,
      Establishment_Status = Final_Establishment_Status,
      Employment_Source,
      Wage_Source,
      Establishment_Source
    ),
  
  industry_data |>
    filter(!Geography %in% county_reference$MSA) |>
    transmute(
      Geography,
      Year,
      Quarter,
      NAICS_Code,
      
      Employment_Status = if_else(
        Source_Status == "published",
        "complete", Source_Status
      ),
      
      Wage_Status = Employment_Status,
      
      Establishment_Status = case_when(
        Source_Status == "no establishments" ~
          "no establishments",
        !is.na(Establishments) ~ "complete",
        TRUE ~ Source_Status
      ),
      
      Employment_Source = "BLS",
      Wage_Source = "BLS",
      Establishment_Source = "BLS"
    )
)

combined_analysis <- combined_analysis |>
  left_join(
    industry_status,
    by = c("Geography", "Year", "Quarter", "NAICS_Code")
  ) |>
  left_join(
    industry_reference,
    by = c("Year", "NAICS_Code")
  )

stopifnot(
  nrow(combined_analysis) == nrow(expected_records),
  !anyNA(combined_analysis$Employment_Status),
  !anyNA(combined_analysis$Wage_Status),
  !anyNA(combined_analysis$Establishment_Status),
  !anyNA(combined_analysis$NAICS_Version)
)

# 74. Combine individual industries and technology aggregates.

analysis_data <- bind_rows(
  combined_analysis,
  technology_aggregates |>
    mutate(
      Employment_Source = "Industry aggregate",
      Wage_Source = "Industry aggregate",
      Establishment_Source = "Industry aggregate",
      
      Month1_Upper_Bound = if_else(
        Employment_Status == "complete",
        NA_real_, Month1_Upper_Bound
      ),
      
      Month2_Upper_Bound = if_else(
        Employment_Status == "complete",
        NA_real_, Month2_Upper_Bound
      ),
      
      Month3_Upper_Bound = if_else(
        Employment_Status == "complete",
        NA_real_, Month3_Upper_Bound
      )
    )
) |>
  arrange(Geography, Year, Quarter, NAICS_Code)

stopifnot(
  nrow(analysis_data) ==
    nrow(expected_records) + expected_aggregate_records * 2,
  !anyDuplicated(analysis_data[c(
    "Geography", "Year", "Quarter", "NAICS_Code"
  )])
)

message("Industry aggregate validation: PASS")

## H. Long-format dataset preparation ##

# 75. Prepare monthly employment records.

monthly_employment <- analysis_data |>
  select(
    Geography,
    Year,
    Quarter,
    NAICS_Code,
    NAICS_Version,
    Employment_Status,
    Employment_Source,
    Month1_Employment,
    Month2_Employment,
    Month3_Employment
  ) |>
  pivot_longer(
    cols = c(
      Month1_Employment,
      Month2_Employment,
      Month3_Employment
    ),
    names_to = "Month_Position",
    values_to = "Employment"
  ) |>
  mutate(
    Month_Position = case_when(
      Month_Position == "Month1_Employment" ~ 1,
      Month_Position == "Month2_Employment" ~ 2,
      Month_Position == "Month3_Employment" ~ 3
    ),
    
    Month = (Quarter - 1) * 3 + Month_Position
  ) |>
  arrange(Geography, Year, Month, NAICS_Code)

stopifnot(
  nrow(monthly_employment) == nrow(analysis_data) * 3
)

# 76. Attach monthly employment bounds and contributions.

monthly_bounds <- analysis_data |>
  select(
    Geography,
    Year,
    Quarter,
    NAICS_Code,
    starts_with("Employment_Month"),
    Month1_Upper_Bound,
    Month2_Upper_Bound,
    Month3_Upper_Bound,
    Complete_Month1_Sum,
    Complete_Month2_Sum,
    Complete_Month3_Sum,
    Lower_Bound_Month1_Sum,
    Lower_Bound_Month2_Sum,
    Lower_Bound_Month3_Sum
  )

monthly_employment <- monthly_employment |>
  left_join(
    monthly_bounds,
    by = c("Geography", "Year", "Quarter", "NAICS_Code")
  ) |>
  mutate(
    Employment_Lower_Bound = case_when(
      Month_Position == 1 ~ Employment_Month1_Lower_Bound,
      Month_Position == 2 ~ Employment_Month2_Lower_Bound,
      Month_Position == 3 ~ Employment_Month3_Lower_Bound
    ),
    
    Employment_Upper_Bound = case_when(
      Month_Position == 1 ~ Month1_Upper_Bound,
      Month_Position == 2 ~ Month2_Upper_Bound,
      Month_Position == 3 ~ Month3_Upper_Bound
    ),
    
    Complete_Contribution = case_when(
      Month_Position == 1 ~ Complete_Month1_Sum,
      Month_Position == 2 ~ Complete_Month2_Sum,
      Month_Position == 3 ~ Complete_Month3_Sum
    ),
    
    Lower_Bound_Contribution = case_when(
      Month_Position == 1 ~ Lower_Bound_Month1_Sum,
      Month_Position == 2 ~ Lower_Bound_Month2_Sum,
      Month_Position == 3 ~ Lower_Bound_Month3_Sum
    )
  ) |>
  select(
    Geography, Year, Quarter, Month,
    NAICS_Code, NAICS_Version,
    Employment_Status, Employment_Source,
    Employment,
    Employment_Lower_Bound,
    Employment_Upper_Bound,
    Complete_Contribution,
    Lower_Bound_Contribution
  )

stopifnot(
  nrow(monthly_employment) == nrow(analysis_data) * 3
)

# 77. Prepare quarterly wage records.

quarterly_wages <- analysis_data |>
  select(
    Geography,
    Year,
    Quarter,
    NAICS_Code,
    NAICS_Version,
    Wage_Status,
    Wage_Source,
    Quarterly_Wages,
    Quarterly_Wages_Lower_Bound,
    Wages_Upper_Bound,
    Complete_Wages_Sum,
    Lower_Bound_Wages_Sum
  ) |>
  arrange(Geography, Year, Quarter, NAICS_Code)

stopifnot(nrow(quarterly_wages) == nrow(analysis_data))

# 78. Prepare quarterly establishment records.

quarterly_establishments <- analysis_data |>
  select(
    Geography,
    Year,
    Quarter,
    NAICS_Code,
    NAICS_Version,
    Establishment_Status,
    Establishment_Source,
    Establishments,
    Establishment_Lower_Bound,
    Establishments_Upper_Bound,
    Complete_Establishments_Sum,
    Lower_Bound_Establishments_Sum
  ) |>
  arrange(Geography, Year, Quarter, NAICS_Code)

stopifnot(
  nrow(quarterly_establishments) == nrow(analysis_data)
)

# 79. Combine measurements into one long-format dataset.

analysis_long <- bind_rows(
  monthly_employment |>
    transmute(
      Geography, Year, Quarter, Month,
      NAICS_Code, NAICS_Version,
      Frequency = "Monthly",
      Measure = "Employment",
      Status = Employment_Status,
      Source = Employment_Source,
      Value = Employment,
      Lower_Bound = Employment_Lower_Bound,
      Upper_Bound = Employment_Upper_Bound,
      Complete_Contribution,
      Lower_Bound_Contribution
    ),
  
  quarterly_wages |>
    transmute(
      Geography, Year, Quarter,
      Month = NA_real_,
      NAICS_Code, NAICS_Version,
      Frequency = "Quarterly",
      Measure = "Nominal wages",
      Status = Wage_Status,
      Source = Wage_Source,
      Value = Quarterly_Wages,
      Lower_Bound = Quarterly_Wages_Lower_Bound,
      Upper_Bound = Wages_Upper_Bound,
      Complete_Contribution = Complete_Wages_Sum,
      Lower_Bound_Contribution = Lower_Bound_Wages_Sum
    ),
  
  quarterly_establishments |>
    transmute(
      Geography, Year, Quarter,
      Month = NA_real_,
      NAICS_Code, NAICS_Version,
      Frequency = "Quarterly",
      Measure = "Establishments",
      Status = Establishment_Status,
      Source = Establishment_Source,
      Value = Establishments,
      Lower_Bound = Establishment_Lower_Bound,
      Upper_Bound = Establishments_Upper_Bound,
      Complete_Contribution = Complete_Establishments_Sum,
      Lower_Bound_Contribution = Lower_Bound_Establishments_Sum
    )
) |>
  arrange(Geography, Year, Quarter, NAICS_Code, Measure, Month)

stopifnot(
  nrow(analysis_long) == nrow(analysis_data) * 5,
  !anyDuplicated(analysis_long[c(
    "Geography", "Year", "Quarter", "Month",
    "NAICS_Code", "Measure"
  )])
)

message("Long-format preparation: PASS")

## I. Wage deflation  ##

# 80. Import and prepare Midwest CPI-U data.

cpi_monthly <- read_csv(
  "data/CUUR0200SA0.csv",
  show_col_types = FALSE
) |>
  transmute(
    Year = as.integer(format(observation_date, "%Y")),
    Month = as.integer(format(observation_date, "%m")),
    CPI = CUUR0200SA0
  ) |>
  mutate(
    Quarter = ceiling(Month / 3)
  ) |>
  filter(
    Year >= start_year,
    Year < end_year |
      (Year == end_year & Quarter <= end_quarter)
  )

stopifnot(
  !anyDuplicated(cpi_monthly[c("Year", "Month")]),
  all(cpi_monthly$CPI[!is.na(cpi_monthly$CPI)] > 0)
)

# 81. Calculate quarterly CPI.

cpi_quarterly <- cpi_monthly |>
  group_by(Year, Quarter) |>
  summarise(
    Available_Months = sum(!is.na(CPI)),
    Quarterly_CPI = mean(CPI, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    CPI_Status = case_when(
      Available_Months == 3 ~ "complete",
      Available_Months > 0 ~ "partial coverage",
      TRUE ~ "unavailable"
    )
  )

expected_cpi_quarters <- expected_records |>
  distinct(Year, Quarter)

stopifnot(
  nrow(cpi_quarterly) == nrow(expected_cpi_quarters),
  nrow(anti_join(
    expected_cpi_quarters,
    cpi_quarterly,
    by = c("Year", "Quarter")
  )) == 0
)

# 82. Calculate the base CPI and wage adjustment factors.

cpi_base <- cpi_monthly |>
  filter(Year == cpi_base_year) |>
  summarise(
    Base_CPI = mean(CPI, na.rm = TRUE)
  ) |>
  pull(Base_CPI)

cpi_quarterly <- cpi_quarterly |>
  mutate(
    Adjustment_Factor = cpi_base / Quarterly_CPI
  )

stopifnot(
  !anyNA(cpi_quarterly$Adjustment_Factor),
  all(cpi_quarterly$Adjustment_Factor > 0)
)

# 83. Calculate real wages in constant 2025 dollars.

quarterly_wages <- quarterly_wages |>
  left_join(
    cpi_quarterly,
    by = c("Year", "Quarter")
  ) |>
  mutate(
    Real_Wages =
      Quarterly_Wages * Adjustment_Factor,
    
    Real_Wages_Lower_Bound =
      Quarterly_Wages_Lower_Bound * Adjustment_Factor,
    
    Real_Wages_Upper_Bound =
      Wages_Upper_Bound * Adjustment_Factor,
    
    Real_Complete_Wages_Sum =
      Complete_Wages_Sum * Adjustment_Factor,
    
    Real_Lower_Bound_Wages_Sum =
      Lower_Bound_Wages_Sum * Adjustment_Factor
  )

stopifnot(
  nrow(quarterly_wages) == nrow(analysis_data),
  !anyNA(quarterly_wages$Adjustment_Factor),
  
  all(is.na(quarterly_wages$Quarterly_Wages) ==
        is.na(quarterly_wages$Real_Wages)),
  
  all(is.na(quarterly_wages$Quarterly_Wages_Lower_Bound) ==
        is.na(quarterly_wages$Real_Wages_Lower_Bound)),
  
  all(is.na(quarterly_wages$Wages_Upper_Bound) ==
        is.na(quarterly_wages$Real_Wages_Upper_Bound))
)

# 84. Add real wages to the long-format dataset.

real_wage_records <- quarterly_wages |>
  transmute(
    Geography, Year, Quarter,
    Month = NA_real_,
    NAICS_Code, NAICS_Version,
    Frequency = "Quarterly",
    Measure = "Real wages",
    Status = Wage_Status,
    Source = Wage_Source,
    Value = Real_Wages,
    Lower_Bound = Real_Wages_Lower_Bound,
    Upper_Bound = Real_Wages_Upper_Bound,
    Complete_Contribution = Real_Complete_Wages_Sum,
    Lower_Bound_Contribution = Real_Lower_Bound_Wages_Sum
  )

analysis_long <- bind_rows(
  analysis_long,
  real_wage_records
) |>
  arrange(
    Geography, Year, Quarter,
    NAICS_Code, Measure, Month
  )

stopifnot(
  nrow(analysis_long) == nrow(analysis_data) * 6,
  !anyDuplicated(analysis_long[c(
    "Geography", "Year", "Quarter", "Month",
    "NAICS_Code", "Measure"
  )])
)

# 85. Attach CPI metadata to real wage records.

analysis_long <- analysis_long |>
  left_join(
    cpi_quarterly,
    by = c("Year", "Quarter")
  ) |>
  mutate(
    CPI_Series = if_else(
      Measure == "Real wages",
      "CUUR0200SA0", NA_character_
    ),
    
    CPI_Base_Year = if_else(
      Measure == "Real wages",
      cpi_base_year, NA_real_
    ),
    
    CPI_Base_Value = if_else(
      Measure == "Real wages",
      cpi_base, NA_real_
    ),
    
    Quarterly_CPI = if_else(
      Measure == "Real wages",
      Quarterly_CPI, NA_real_
    ),
    
    Adjustment_Factor = if_else(
      Measure == "Real wages",
      Adjustment_Factor, NA_real_
    ),
    
    CPI_Status = if_else(
      Measure == "Real wages",
      CPI_Status, NA_character_
    ),
    
    Available_Months = if_else(
      Measure == "Real wages",
      Available_Months, NA_real_
    )
  )

stopifnot(
  nrow(analysis_long) == nrow(analysis_data) * 6,
  
  !anyNA(
    analysis_long$Adjustment_Factor[
      analysis_long$Measure == "Real wages"
    ]
  )
)

message("Wage deflation validation: PASS")

## J. Metadata and final validation ##

# 86. Restore aggregate component counts.

aggregate_counts <- technology_aggregates |>
  select(
    Geography, Year, Quarter, NAICS_Code,
    Total_Components,
    Employment_Complete_Components,
    Employment_Lower_Bound_Components,
    Wage_Complete_Components,
    Wage_Lower_Bound_Components,
    Establishment_Complete_Components,
    Establishment_Lower_Bound_Components
  )

analysis_long <- analysis_long |>
  left_join(
    aggregate_counts,
    by = c("Geography", "Year", "Quarter", "NAICS_Code")
  ) |>
  mutate(
    Complete_Components = case_when(
      Measure == "Employment" ~
        Employment_Complete_Components,
      Measure == "Establishments" ~
        Establishment_Complete_Components,
      Measure %in% c("Nominal wages", "Real wages") ~
        Wage_Complete_Components
    ),
    
    Lower_Bound_Components = case_when(
      Measure == "Employment" ~
        Employment_Lower_Bound_Components,
      Measure == "Establishments" ~
        Establishment_Lower_Bound_Components,
      Measure %in% c("Nominal wages", "Real wages") ~
        Wage_Lower_Bound_Components
    )
  ) |>
  select(
    -Employment_Complete_Components,
    -Employment_Lower_Bound_Components,
    -Wage_Complete_Components,
    -Wage_Lower_Bound_Components,
    -Establishment_Complete_Components,
    -Establishment_Lower_Bound_Components
  )

stopifnot(
  nrow(analysis_long) == nrow(analysis_data) * 6
)

# 87. Clean aggregate contribution fields.

analysis_long <- analysis_long |>
  mutate(
    Complete_Contribution = if_else(
      !is.na(Complete_Components) &
        Complete_Components == 0,
      NA_real_,
      Complete_Contribution
    ),
    
    Lower_Bound_Contribution = if_else(
      !is.na(Lower_Bound_Components) &
        Lower_Bound_Components == 0,
      NA_real_,
      Lower_Bound_Contribution
    )
  )

stopifnot(
  nrow(analysis_long) == nrow(analysis_data) * 6
)

stopifnot(
  !any(
    analysis_long$Complete_Components == 0 &
      !is.na(analysis_long$Complete_Contribution),
    na.rm = TRUE
  ),
  
  !any(
    analysis_long$Lower_Bound_Components == 0 &
      !is.na(analysis_long$Lower_Bound_Contribution),
    na.rm = TRUE
  )
)

# 88. Add the zero-employment flag.

analysis_long <- analysis_long |>
  mutate(
    Zero_Employment_Flag = case_when(
      Measure == "Employment" &
        !is.na(Value) ~ Value == 0,
      
      TRUE ~ NA
    )
  )

stopifnot(
  nrow(analysis_long) == nrow(analysis_data) * 6,
  
  all(is.na(
    analysis_long$Zero_Employment_Flag[
      analysis_long$Measure != "Employment"
    ]
  ))
)

# 89. Verify metropolitan area delineations.

crosswalk_2013 <- read_excel(
  "data/qcew-county-msa-csa-crosswalk.xlsx",
  sheet = "Feb. 2013 Crosswalk"
)

crosswalk_2023 <- read_excel(
  "data/qcew-county-msa-csa-crosswalk.xlsx",
  sheet = "Jul. 2023 Crosswalk"
)

# 90. Compare official county memberships.

msa_reference <- geo_reference |>
  filter(Geography %in% county_reference$MSA) |>
  select(
    MSA = Geography,
    MSA_Code = Area_Code
  )

expected_membership <- county_reference |>
  left_join(msa_reference, by = "MSA") |>
  select(MSA_Code, County_Code = Area_Code)

membership_2013 <- crosswalk_2013 |>
  transmute(
    MSA_Code = as.character(`MSA Code`),
    County_Code = as.character(`County Code`)
  ) |>
  filter(MSA_Code %in% msa_reference$MSA_Code)

membership_2023 <- crosswalk_2023 |>
  transmute(
    MSA_Code = as.character(`MSA Code`),
    County_Code = as.character(`County Code`)
  ) |>
  filter(MSA_Code %in% msa_reference$MSA_Code)

stopifnot(
  nrow(membership_2013) == nrow(expected_membership),
  nrow(membership_2023) == nrow(expected_membership),
  
  setequal(expected_membership, membership_2013),
  setequal(expected_membership, membership_2023)
)

message("Metropolitan delineation validation: PASS")

# 91. Add geography classifications.

geography_metadata <- source_geographies |>
  select(Geography, Area_Code) |>
  mutate(
    Geography_Type = case_when(
      Geography == "Minnesota_Statewide" ~ "State",
      Geography %in% county_reference$MSA ~ "MSA",
      TRUE ~ "County"
    )
  )

analysis_long <- analysis_long |>
  left_join(
    geography_metadata,
    by = "Geography"
  )

stopifnot(
  nrow(analysis_long) == nrow(analysis_data) * 6,
  !anyNA(analysis_long$Area_Code),
  !anyNA(analysis_long$Geography_Type)
)

# 92. Add industry classifications.

analysis_long <- analysis_long |>
  mutate(
    Industry_Group = case_when(
      NAICS_Code == private_total_code ~ "Private total",
      NAICS_Code == "31-33" ~ "Manufacturing",
      NAICS_Code %in% manufacturing_codes ~
        "Manufacturing subsector",
      NAICS_Code == information_code ~ "Information",
      NAICS_Code == telecom_code ~ "Telecommunications",
      NAICS_Code == "HT" ~ "High-tech",
      NAICS_Code == "HT_PLUS_517" ~ "High-tech plus telecom",
      NAICS_Code %in% ht_crosswalk$NAICS_2017 |
        NAICS_Code %in% ht_crosswalk$NAICS_2022 ~
        "High-tech component",
      TRUE ~ "Unclassified"
    ),
    
    Industry_Type = if_else(
      NAICS_Code %in% c("HT", "HT_PLUS_517"),
      "Custom aggregate",
      "QCEW industry"
    )
  )

stopifnot(
  nrow(analysis_long) == nrow(analysis_data) * 6,
  !anyNA(analysis_long$Industry_Group),
  !any(analysis_long$Industry_Group == "Unclassified")
)

# 93. Add measurement units.

analysis_long <- analysis_long |>
  mutate(
    Unit = case_when(
      Measure == "Employment" ~ "Jobs",
      Measure == "Establishments" ~ "Establishments",
      Measure == "Nominal wages" ~ "Current USD",
      Measure == "Real wages" ~ "Constant 2025 USD"
    )
  )

stopifnot(
  nrow(analysis_long) == nrow(analysis_data) * 6,
  !anyNA(analysis_long$Unit)
)

# 94. Validate final values and bounds.

final_validation <- analysis_long |>
  summarise(
    Negative_Values = sum(Value < 0, na.rm = TRUE),
    
    Negative_Lower_Bounds =
      sum(Lower_Bound < 0, na.rm = TRUE),
    
    Negative_Upper_Bounds =
      sum(Upper_Bound < 0, na.rm = TRUE),
    
    Invalid_Intervals =
      sum(Lower_Bound > Upper_Bound + 0.000001,
          na.rm = TRUE),
    
    Complete_Contribution_Above_Upper =
      sum(Complete_Contribution > Upper_Bound + 0.000001,
          na.rm = TRUE),
    
    Lower_Contribution_Above_Upper =
      sum(Lower_Bound_Contribution > Upper_Bound + 0.000001,
          na.rm = TRUE),
    
    Missing_Complete_Values = sum(
      Status %in% c("complete", "no establishments") &
        is.na(Value)
    ),
    
    Unexpected_Exact_Values = sum(
      !Status %in% c("complete", "no establishments") &
        !is.na(Value)
    )
  )

print(final_validation, width = Inf)

stopifnot(all(final_validation == 0))

message("Final value and bound validation: PASS")

# 95. Classify data availability.

analysis_long <- analysis_long |>
  mutate(
    Availability_Status = case_when(
      !is.na(Value) ~ "Exact value",
      
      (!is.na(Lower_Bound) |
         !is.na(Complete_Contribution) |
         !is.na(Lower_Bound_Contribution)) &
        !is.na(Upper_Bound) ~ "Both bounds",
      
      !is.na(Lower_Bound) |
        !is.na(Complete_Contribution) |
        !is.na(Lower_Bound_Contribution) ~ "Lower information only",
      
      !is.na(Upper_Bound) ~ "Upper bound only",
      
      TRUE ~ "No value or bounds"
    )
  )

stopifnot(
  nrow(analysis_long) == nrow(analysis_data) * 6,
  !anyNA(analysis_long$Availability_Status)
)

analysis_long |>
  count(Measure, Availability_Status) |>
  print()

# 96. Organize final dataset columns.

analysis_long <- analysis_long |>
  select(
    Geography,
    Geography_Type,
    Area_Code,
    
    Year,
    Quarter,
    Month,
    Frequency,
    
    NAICS_Code,
    NAICS_Version,
    Industry_Group,
    Industry_Type,
    
    Measure,
    Unit,
    
    Value,
    Lower_Bound,
    Upper_Bound,
    Complete_Contribution,
    Lower_Bound_Contribution,
    
    Status,
    Availability_Status,
    Source,
    Zero_Employment_Flag,
    
    Total_Components,
    Complete_Components,
    Lower_Bound_Components,
    
    CPI_Series,
    CPI_Base_Year,
    CPI_Base_Value,
    Quarterly_CPI,
    Adjustment_Factor,
    CPI_Status,
    Available_Months
  ) |>
  arrange(
    Geography, Year, Quarter,
    NAICS_Code, Measure, Month
  )

stopifnot(
  nrow(analysis_long) == nrow(analysis_data) * 6,
  ncol(analysis_long) == 32,
  
  !anyDuplicated(analysis_long[c(
    "Geography", "Year", "Quarter", "Month",
    "NAICS_Code", "Measure"
  )])
)

message("Final dataset structure: PASS")

## K. Dataset export ## 

# 97. Export the working analysis-ready dataset.

dir.create("outputs", showWarnings = FALSE)

output_file <- file.path(
  "outputs",
  paste0(
    "QCEW_Analysis_Ready_",
    start_year, "_",
    end_year, "Q", end_quarter,
    "_Cleaned_Working.csv"
  )
)

write_csv(
  analysis_long,
  output_file,
  na = ""
)

stopifnot(file.exists(output_file))

print(data.frame(
  File = output_file,
  Records = nrow(analysis_long),
  Columns = ncol(analysis_long),
  File_Size_MB = round(
    file.info(output_file)$size / 1024^2, 2
  )
))










