# ================================================================
# Load required packages
# ================================================================

# Using pacman::p_load automatically installs (if missing) and loads packages
pacman::p_load(
  
  # ------------------------------------------------
  # Project and workflow management
  here,         # manage file paths relative to project root
  rio,          # import/export of many data formats
  openxlsx,     # work with Excel files
  remotes,      # install packages from GitHub
  
  # ------------------------------------------------
  # Data wrangling & management
  tidyverse,    # core data wrangling, plotting, etc.
  dplyr,        # (already included in tidyverse, but listed for clarity)
  tidyr,        # tidy data reshaping
  data.table,   # fast data manipulation
  stringr,      # string handling (included in tidyverse)
  lubridate,    # working with dates
  tibble,       # tidyverse-style data frames
  skimr,        # data exploration / summary
  janitor,      # data cleaning and simple tables
  naniar,       # handle missing data
  sqldf,        # run SQL queries on data frames
  purrr,        # functional programming (included in tidyverse)
  foreign,      # read data from other statistical packages
  eeptools,     # epidemiology tools (e.g., age calculation)
  epikit,       # useful epi functions
  
  # ------------------------------------------------
  # Tables & reporting
  gtsummary,    # summary and regression tables
  flextable,    # nice tables for Word/PowerPoint
  gt,           # modern tables for reporting
  kableExtra,   # enhance knitr::kable tables
  formattable,  # create flexible tables
  pivottabler,  # pivot tables in R
  writexl,      # write Excel files
  knitr,        # dynamic reporting
  rmarkdown,    # generate reports (PDF, Word, HTML, etc.)
  flexdashboard,# dashboards with R Markdown
  summaryBox,   # simple summary statistics boxes
  
  # ------------------------------------------------
  # Visualization
  ggplot2,      # main plotting system
  cowplot,      # combine multiple plots
  RColorBrewer, # color palettes
  viridis,      # colorblind-friendly palettes
  wesanderson,  # Wes Anderson color palettes
  gghighlight,  # highlight subset of data
  ggrepel,      # avoid overlapping labels
  ggExtra,      # marginal plots, etc.
  ggh4x,        # ggplot2 extensions
  apyramid,     # age pyramids
  EpiCurve,     # epidemic curve plots
  incidence,    # incidence plots
  plotly,       # interactive plots
  highcharter,  # interactive charts
  scales,       # scale functions for ggplot
  
  # ------------------------------------------------
  # Spatial / mapping
  sf,           # simple features for spatial data
  sp,           # spatial data classes
  maps,         # basic maps
  leaflet,      # interactive maps
  tmap,         # thematic maps
  ggmap,        # overlay ggplot with maps
  osmdata,      # OpenStreetMap data
  tidygeocoder, # geocoding
  htmlwidgets,  # interactive widgets for web visualizations
  
  # ------------------------------------------------
  # Web apps
  shiny,            # web applications
  shinydashboard,   # dashboards with Shiny
  
  # ------------------------------------------------
  # Other utilities
  glue,         # string interpolation
  jsonlite,     # work with JSON
  RCurl,        # curl for HTTP requests
  stringdist,   # string distance measures
  fuzzyjoin     # join tables using approximate matching
)


# ================================================================
# Connect to DHIS2 API and download data
# ================================================================

# NOTE:
# This section is provided as an example. 
# You must provide your own DHIS2 API URL, username, and password. 
# No data is included in this repository.

# Example (disabled for GitHub):
 apiurl <- "https://your_dhis2_instance.org/api/analytics?dimension=..."
 getdata <- getURL(apiurl,
                   userpwd = "your_username:your_password",
                   httpauth = 1L,
                   header = FALSE,
                   ssl.verifypeer = FALSE)
 jsondata <- fromJSON(getdata, flatten = TRUE)

# ------------------------------------------------
# Processing structure (only works if jsondata is available)
# ------------------------------------------------
 headers   <- jsondata$headers
 header_row <- as.character(headers$column)
 header_row <- as.data.frame(t(header_row))
 rowsdata   <- jsondata$rows
 headersDF  <- as.data.frame(header_row)
 data_pre   <- as.data.frame(rowsdata)
 colnames(data_pre) <- headersDF[1, ]
cas_clean <- as.data.frame(data_pre)

# ------------------------------------------------
# Example expected variables (adapt this to your own DHIS2 dataset):
# - orgUnit      : Health facility code or name
# - period       : Reporting period (e.g., YYYYMM)
# - dataElement  : Indicator or variable name
# - value        : Reported value (numeric)



#Import dummy raw data from CSV ---
# (This mimics what you’d get from DHIS2 before cleaning)

cas_clean <- read.csv("casescholera_dummy_raw.csv", stringsAsFactors = FALSE)

# ---------------------------------------------------------
# 1) Clean names
# ---------------------------------------------------------
cas_clean <- cas_raw %>%
  janitor::clean_names()   # makes names snake_case

# ---------------------------------------------------------
# 2) Replace empty strings with NA (first step)
#    - important so later default assignment is consistent
# ---------------------------------------------------------
cas_clean <- cas_clean %>%
  mutate(across(everything(), ~ na_if(., "")))

# ---------------------------------------------------------
# 3) Detect & parse date variables
#    - heuristic: columns containing "date", "report", "incident", "dob", "birth", "period"
#    - also allow user override by specifying `date_vars_override`
# ---------------------------------------------------------
date_vars_override <- NULL   # e.g. c("reporting_date", "incident_date"); leave NULL to auto-detect

if (is.null(date_vars_override)) {
  date_candidates <- names(cas_clean)[grepl("date|report|incident|dob|birth|period", names(cas_clean), ignore.case = TRUE)]
} else {
  date_candidates <- intersect(date_vars_override, names(cas_clean))
}

# Keep only those candidates that look like dates when converted (safe check)
date_vars <- date_candidates[ sapply(date_candidates, function(col) {
  x <- cas_clean[[col]]
  # convert to character first; then check first 10 chars look like YYYY-MM-DD or YYYY/MM/DD
  charx <- as.character(x)
  sample_vals <- na.omit(head(charx, 50))
  if (length(sample_vals) == 0) return(FALSE)
  any(grepl("^\\d{4}[-/]", sample_vals))  # crude heuristic
}) ]

# Convert using substr then as.Date (keeps safe if datetime included)
if (length(date_vars) > 0) {
  cas_clean <- cas_clean %>%
    mutate(across(all_of(date_vars),
                  ~ as.Date(substr(as.character(.), 1, 10)),
                  .names = "{.col}"))
  message("Parsed date variables: ", paste(date_vars, collapse = ", "))
} else {
  message("No likely date variables auto-detected. If you have date columns, set date_vars_override.")
}


# ---------------------------------------------------------
# 4) Convert factor variables
#    - heuristic: character columns with limited distinct values OR user override
# ---------------------------------------------------------
factor_vars_override <- NULL  # e.g. c("gender","region"); leave NULL to auto-detect

if (is.null(factor_vars_override)) {
  # auto-detect character columns with <= threshold unique values
  uniq_thresh <- 50
  factor_vars <- names(cas_clean)[sapply(cas_clean, function(x) {
    (is.character(x) || is.factor(x)) && (length(unique(na.omit(as.character(x)))) <= uniq_thresh)
  })]
} else {
  factor_vars <- intersect(factor_vars_override, names(cas_clean))
}

if (length(factor_vars) > 0) {
  cas_clean <- cas_clean %>%
    mutate(across(all_of(factor_vars), ~ as.factor(as.character(.))))
  message("Converted to factor: ", paste(factor_vars, collapse = ", "))
} else {
  message("No factor variables auto-detected (or none matched override).")
}

# ---------------------------------------------------------
# 5) Convert numeric variables
#    - detect existing numeric columns + character columns that look numeric
# ---------------------------------------------------------
# numeric already
numeric_existing <- names(cas_clean)[sapply(cas_clean, is.numeric)]

# character columns that are numeric-like (all non-NA values match numeric pattern)
numeric_like <- names(cas_clean)[sapply(cas_clean, function(x) {
  is.character(x) &&
    length(na.omit(x)) > 0 &&
    all(grepl("^[-+]?[0-9]*\\.?[0-9]+$", na.omit(x)))
})]

numeric_vars <- unique(c(numeric_existing, numeric_like))

if (length(numeric_vars) > 0) {
  cas_clean <- cas_clean %>%
    mutate(across(all_of(numeric_vars), ~ as.numeric(as.character(.))))
  message("Numeric columns: ", paste(numeric_vars, collapse = ", "))
} else {
  message("No numeric variables detected.")
}

# ---------------------------------------------------------
# 6) Convert numeric 0/1 columns to logical (TRUE/FALSE)
#    - detect numeric cols whose non-NA values are subset of {0,1}
# ---------------------------------------------------------
binary_numeric_cols <- names(cas_clean)[sapply(cas_clean, function(x) {
  is.numeric(x) && all(na.omit(unique(x)) %in% c(0, 1))
})]

if (length(binary_numeric_cols) > 0) {
  cas_clean <- cas_clean %>%
    mutate(across(all_of(binary_numeric_cols), ~ ifelse(is.na(.), NA, as.logical(.))))
  message("Converted binary numeric to logical: ", paste(binary_numeric_cols, collapse = ", "))
} else {
  message("No binary 0/1 numeric columns detected.")
}

# ---------------------------------------------------------
# 7) Assess completeness (missing percentage per variable)
#    - modern tidy approach
# ---------------------------------------------------------
raw_completeness <- cas_clean %>%
  summarise(across(everything(), ~ mean(is.na(.)) * 100)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "missing_percent") %>%
  arrange(desc(missing_percent))

# Print or save the table as needed
print(raw_completeness)

# ---------------------------------------------------------
# 8) Assign default values based on blank/missing variables
#    - Two approaches shown: automated rules (cautious) OR explicit mapping (recommended)
#    - Automated rules:
#        * logical/binary -> NA -> FALSE (or 0)
#        * numeric -> NA -> 0 (use with caution)
#        * factor/character -> NA -> "Unknown"
#    - Better: provide explicit named vector/list with column-specific defaults
# ---------------------------------------------------------
# ---- Automated rules (apply only if you want global defaults) ----
apply_auto_defaults <- FALSE   # safer default: FALSE. Set TRUE if you want automatic filling.

if (apply_auto_defaults) {
  # logical/binary -> FALSE
  logic_cols <- names(cas_clean)[sapply(cas_clean, is.logical)]
  cas_clean <- cas_clean %>%
    mutate(across(all_of(logic_cols), ~ replace_na(., FALSE)))
  
  # numeric -> 0
  numeric_cols2 <- names(cas_clean)[sapply(cas_clean, is.numeric)]
  cas_clean <- cas_clean %>%
    mutate(across(all_of(setdiff(numeric_cols2, binary_numeric_cols)), ~ replace_na(., 0)))
  
  # factor/character -> "Unknown"
  char_cols <- names(cas_clean)[sapply(cas_clean, function(x) is.character(x) || is.factor(x))]
  cas_clean <- cas_clean %>%
    mutate(across(all_of(char_cols), ~ replace_na(as.character(.), "Unknown")))
  
  message("Automated default assignment applied (use with caution).")
}


# ---------------------------------------------------------
# 9) Final selection and filtering by date range (user-specified)
#    - choose the date column to filter on (auto-detect or override)
# ---------------------------------------------------------
# User sets the start & end date (example)
start_date <- as.Date("2022-10-05")   # replace locally as needed
end_date   <- as.Date("2023-06-30")   # replace locally as needed

# choose filtering date column (prefer incident_date, then reporting_date)
filter_date_candidates <- c("incident_date", "reporting_date", date_vars)
filter_date <- intersect(filter_date_candidates, names(cas_clean))[1]

if (is.na(filter_date) || is.null(filter_date)) {
  stop("No date column found for filtering. Set a filter date column or ensure dates parsed.")
} else {
  cas_final <- cas_clean %>%
    filter(!is.na(.data[[filter_date]]),
           .data[[filter_date]] >= start_date,
           .data[[filter_date]] <= end_date)
  message("Final dataset filtered by ", filter_date, " between ", start_date, " and ", end_date,
          " (n = ", nrow(cas_final), ").")
}

# cas_final is the processed dataset ready for downstream steps (summaries, tables, plots).

cas_final <- read.csv("casescholera_dummy_cleaned.csv", stringsAsFactors = FALSE)


cas_final <- cas_final %>% 
  select("tea_ch_id_code" ,"reporting_date","tea_ch_address","tea_ch_locality","tea_ch_caza" , "tea_ch_lab_result","tea_ch_event","de_ch_s2_watery_diarrhea","de_ch_s3_bloody_diarrhea","de_ch_s4_diarrhea_frequency_day","de_ch_s8_dehydration","de_ch_inpatient","de_cho_ou_death","de_cho_duplicate","de_cho_s2_18_culture","incident_date","death","iso_year","iso_week","epi_week")


# Only selected variables are used in this workflow.
# See README.md for the data dictionary.

# ================================
# VISUALIZE FACILITY-REPORTED EVENT
# (Suspected vs Confirmed)
# ================================

# Define a custom color palette for "Suspected" and "Confirmed"
custom_colors <- c("suspected" = "red4", "confirmed" = "lightseagreen")


# Epi curve for `tea_ch_event`
epi_tea_ch_event <- ggplot(data = cas_final, mapping = aes(x = epi_week, fill = tea_ch_event)) +
  geom_bar(width = 1, position = "stack") + 
  labs(
    y = "Number of Cases",
    x = "Epidemiological Week",
    fill = "Event Classification"
  ) +
  theme_classic() +
  scale_y_continuous(
    breaks = seq(from = 0, to = 1500, by = 100),
    expand = c(0, 0)
  )  +
  scale_fill_manual(values = custom_colors) +
  theme(
    axis.text.x = element_text(color = "black", size = 10, angle = 45, hjust = 1),
    axis.text.y = element_text(color = "black", size = 14),
    axis.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 22, face = "bold")
  )

# Convert to plotly for interactivity
plotly::ggplotly(epi_tea_ch_event)


# ================================
# CASE CLASSIFICATION WORKFLOW
# Steps:
#   1. Clean & update watery diarrhea (WD)
#   2. Generate summary tables
#   3. Define final clinical CD classification
# ================================

# ---- 1. Clean & update watery diarrhea ----
cas_final <- cas_final %>%
  mutate(
    # Recode WD as Yes/No (NA kept as NA for now)
    watery_diarrhea = case_when(
      de_ch_s2_watery_diarrhea == 1 ~ "Yes",
      de_ch_s2_watery_diarrhea == 0 ~ "No",
      TRUE ~ NA_character_
    ),
    # Fix WD using frequency, dehydration, hospitalization, death, culture
    watery_diarrhea = case_when(
      is.na(watery_diarrhea) & (de_ch_s4_diarrhea_frequency_day >= 3 |
                                  de_ch_s8_dehydration == 1 |
                                  de_ch_inpatient == "yes" |
                                  de_cho_ou_death == 1 |
                                  de_cho_s2_18_culture == "positive") ~ "Yes",
      is.na(watery_diarrhea) ~ "No",   # default to No if none apply
      TRUE ~ watery_diarrhea
    )
  )

# Optional: Assign defaults by date (early vs late period)
cas_final <- cas_final %>%
  mutate(
    reporting_date = as.Date(reporting_date, format = "%d/%m/%Y"),
    watery_diarrhea = case_when(
      is.na(watery_diarrhea) & reporting_date <= as.Date("2022-10-10") ~ "Yes",
      is.na(watery_diarrhea) & reporting_date > as.Date("2022-10-10") ~ "No",
      TRUE ~ watery_diarrhea
    )
  )

# Create categories for Table 1
cas_final <- cas_final %>%
  mutate(
    category = case_when(
      de_ch_s2_watery_diarrhea == "N" ~ "No AWD",
      de_ch_s2_watery_diarrhea == "Y" & de_ch_s4_diarrhea_frequency_day < 3 ~ "Acute watery diarrhea < 3 per 24 hours",
      de_ch_s2_watery_diarrhea == "Y" & de_ch_s4_diarrhea_frequency_day >= 3 ~ "Acute watery diarrhea >= 3 stool per 24 hours",
      de_ch_s2_watery_diarrhea == "Y" & is.na(de_ch_s4_diarrhea_frequency_day) ~ "Acute watery diarrhea with unspecified frequency",
      TRUE ~ "Uncategorized"
    )
  )


# Summarize the number of cases by date and category
cases_by_date <- cas_final %>%
  group_by(reporting_date, category) %>%
  summarise(N = n(), .groups = "drop")




#-------------------------------------

# Summarize by Dehydration
cas_final <- cas_final %>%
  mutate(
    dehydration_category = case_when(
      de_ch_s8_dehydration == "1" ~ "With dehydration",
      de_ch_s8_dehydration == "0" ~ "Without dehydration",
      TRUE ~ "Unspecified dehydration"
    )
  ) 
table2 <- cas_final %>%
  group_by(category, dehydration_category) %>%
  summarize(count = n(), .groups = "drop") %>%
  pivot_wider(
    names_from = dehydration_category,
    values_from = count,
    values_fill = 0
  ) %>%
  mutate(All = rowSums(select(., starts_with("With"), starts_with("Without"), starts_with("Unspecified"))))

# View the result
flextable(table2)

#---------------------------

#Summarize by hospitalization
cas_final <- cas_final %>%
  mutate(
    hospitalization_category = case_when(
      de_ch_inpatient == "yes" ~ "hospitalized",
      de_ch_inpatient == "no" ~ "not hospitalized",
      TRUE ~ "Unspecified hospitalization"
    )
  ) 
table3 <- cas_final%>%
  group_by(category, hospitalization_category) %>%
  summarize(count = n(), .groups = "drop") %>%
  pivot_wider(
    names_from = hospitalization_category,
    values_from = count,
    values_fill = 0
  ) %>%
  mutate(All = rowSums(select(., starts_with("hospitalized"), starts_with("not"), starts_with("Unspecified"))))

# View the result
flextable(adorn_totals(table3))




#---------------------------

#Summarize by death
cas_final <- cas_final %>%
  mutate(
    death_category = case_when(
      death == "Death" ~ "with death",
      death == "Alive" ~ "without death",
      TRUE ~ "Unspecified death"
    )
  ) 
table4 <- cas_final%>%
  group_by(category, death_category) %>%
  summarize(count = n(), .groups = "drop") %>%
  pivot_wider(
    names_from = death_category,
    values_from = count,
    values_fill = 0
  ) %>%
  mutate(All = rowSums(select(., starts_with("with"), starts_with("without"), starts_with("Unspecified"))))

# View the result
flextable(adorn_totals(table4))



#--------------------------


#Summarize by RDT
cas_final <- cas_final %>%
  mutate(
    RDT_category = case_when(
      tea_ch_lab_test == 2 & tea_ch_lab_result == 1 ~ "RDT positive",
      tea_ch_lab_test == 2 & tea_ch_lab_result == 2 ~ "RDT negative",
      tea_ch_lab_test == 2 & tea_ch_lab_result != 1 & tea_ch_lab_result != 2 ~ "RDT Unspecified"
    )
  ) 
table5 <- cas_final%>%
  group_by(category, RDT_category) %>%
  summarize(count = n(), .groups = "drop") %>%
  pivot_wider(
    names_from = RDT_category,
    values_from = count,
    values_fill = 0
  ) %>%
  mutate(All = rowSums(select(., starts_with("RDT positive"), starts_with("RDT negative"),starts_with("RDT Unspecified"))))

# View the result
flextable(adorn_totals(table5))


#--------------------------


#Summarize by culture
cas_final <- cas_final %>%
  mutate(
    culture_category = case_when(
      tea_ch_lab_test == 3 & tea_ch_lab_result == 1 ~ "culture positive",
      tea_ch_lab_test == 3 & tea_ch_lab_result == 2 ~ "culture negative",
      tea_ch_lab_test == 3 & tea_ch_lab_result != 1 & tea_ch_lab_result != 2 ~ "culture Unspecified"
    )
  ) 
table6 <- cas_final%>%
  group_by(category, culture_category) %>%
  summarize(count = n(), .groups = "drop") %>%
  pivot_wider(
    names_from = culture_category,
    values_from = count,
    values_fill = 0
  ) %>%
  mutate(All = rowSums(select(.,starts_with("culture positive"), starts_with("culture pnegative"),starts_with("culture Unspecified"))))

# View the result
flextable(adorn_totals(table6))



#---- clinical 
cas_final <- cas_final %>%
  mutate(
    clinical_cd_final = case_when(
      (category=="Acute watery diarrhea >= 3 stool per 24 hours" & 
         dehydration_category=="Without dehydration" & 
         death_category == "without death" & 
         hospitalization_category == "not hospitalized") ~ "AWD >=3 without complications",
      
      (category=="Acute watery diarrhea with unspecified frequency" | category=="Acute watery diarrhea >= 3 stool per 24 hours" | category=="Acute watery diarrhea < 3 per 24 hours")& (death_category == "with death" | dehydration_category=="With dehydration" | hospitalization_category == "hospitalized") ~ "AWD with complications",
      
      category=="Acute watery diarrhea < 3 per 24 hours" ~ "AWD <3",
      category=="No AWD"  ~ "asymptomatic",
      TRUE ~ "Unspecified"
    )
  )

# Set the factor levels to control stacking order (bottom to top)
cas_final$clinical_cd_final <- factor(
  cas_final$clinical_cd_final,
  levels = c("AWD with complications", "AWD >=3 without complications", "AWD <3","asymptomatic","Unspecified")
)




# Create a reversed factor just for plotting
cas_final <- cas_final %>%
  mutate(clinical_cd_final_reversed = fct_relevel(clinical_cd_final, "Unspecified", "asymptomatic", "AWD <3","AWD >=3 without complications","AWD with complications"))

# Base plot using reversed stacking order for Plotly's behavior
epi_final_clinical <- ggplot(
  data = cas_final,
  mapping = aes(x = epi_week, fill = clinical_cd_final_reversed)
) +
  geom_bar(width = 1, position = "stack") + 
  labs(
    y = "Number of Cases",
    x = "Epidemiological Week",
    fill = "clinical"
  ) +
  theme_classic() +
  scale_y_continuous(
    breaks = seq(from = 0, to = 1500, by = 100),
    expand = c(0, 0)
  ) +
  scale_fill_manual(
    values = c(
      "AWD with complications" = "darkgreen",
      "AWD >=3 without complications" = "seagreen3",
      "AWD <3" = "goldenrod2",
      "asymptomatic" = "firebrick3",
      "Unspecified" = "gray50"
    ),
    breaks = c("AWD with complications", "AWD >=3 without complications", "AWD <3","asymptomatic","Unspecified")  # Fix legend order
  ) +
  theme(
    axis.text.x = element_text(color = "black", size = 10, angle = 45, hjust = 1),
    axis.text.y = element_text(color = "black", size = 14),
    axis.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 22, face = "bold")
  )

# Now convert to Plotly
plotly::ggplotly(epi_final_clinical) %>%
  layout(legend = list(traceorder = "normal"))  # Keep legend in the order we defined


#------ RDT epicurve





cas_final <- cas_final %>%
  mutate(
    diagnosis_category = case_when(
      culture_category == "culture positive" ~ "Culture Positive",
      culture_category == "culture negative" ~ "Culture Negative",
      RDT_category == "RDT positive" ~ "RDT Positive",
      RDT_category == "RDT negative" ~ "RDT Negative",
      TRUE ~ "Not tested"
    ),
    diagnosis_category = factor(diagnosis_category,
                                levels = c("Culture Positive","Culture Negative", "RDT Positive", "RDT Negative", "Not tested"))
  )

# Create the factor in reversed order for stacking
cas_final$diagnosis_category <- factor(
  cas_final$diagnosis_category,
  levels = rev(c("Culture Positive","Culture Negative", "RDT Positive", "RDT Negative", "Not tested"))
)

# Plot
epi_curve_diagnosis <- ggplot(cas_final, aes(x = epi_week, fill = diagnosis_category)) +
  geom_bar(position = "stack", width = 1) +
  labs(
    x = "Epi Week",
    y = "Number of Cases",
    fill = "Diagnosis Category"
  ) +
  theme_classic()+
  scale_y_continuous(
    breaks = seq(from = 0, to = 1500, by = 100),
    expand = c(0, 0)
  )+
  scale_fill_manual(
    values = c(
      "Culture Positive" = "darkgreen",
      "Culture Negative" = "seagreen3",
      "RDT Positive" = "firebrick4",
      "RDT Negative" = "firebrick1",
      "Not tested" = "gray50"
    )
  )+
  theme(
    axis.text.x = element_text(color = "black", size = 10, angle = 45, hjust = 1),
    axis.text.y = element_text(color = "black", size = 14),
    axis.title = element_text(size = 16, face = "bold"),
    legend.text = element_text(size = 20),
    legend.title = element_text(size = 22, face = "bold")
  )

# Interactive
plotly::ggplotly(epi_curve_diagnosis)  # <- No need for traceorder = "reversed"


#------------- final classification

library(dplyr)

cas_final <- cas_final %>%
  mutate(
    final_classification = case_when(
      # Confirmed cases first (gold standard, override clinical)
      diagnosis_category == "Culture Positive" ~ "Confirmed",
      
      # Clinical matched suspected (only if NOT culture positive)
      clinical_cd_final %in% c("AWD with complications", "AWD >=3 without complications") ~ "Suspected",
      
      # Clinical unmatched
      clinical_cd_final %in% c("AWD <3","asymptomatic") ~ "unmatched",
      
      # Missing / insufficient data
      clinical_cd_final == "Unspecified" ~ "Missing data",
      
      # All other situations default to missing
      TRUE ~ "Missing data"
    )
  )

# Now generate table with counts & percentages
table_final <- cas_final %>%
  count(final_classification) %>%
  mutate(percent = round(100 * n / sum(n), 1))

print(table_final)


# Summarize Table 7
table8 <- cas_final %>%
  group_by(final_classification) %>%
  summarize(N = n(), .groups = "drop")

# View Table 7
flextable(table8)


#=============================
# Spatial Analysis – Cholera
#=============================

# --- 1. Load shapefile ---
# Shapefile should contain district polygons (with variables like MAPID and KADA_NA)
district <- sf::st_read(dsn = "districts.shp", quiet = TRUE)


# --- 2. Summarize cases by place of residence ---
# Group cholera line list by district of residence
casestab <- cas_final %>% 
  group_by(KADA_NA) %>% 
  summarise(cases = n_distinct(tea_ch_id_code))   # safer than length()

# Merge case counts with shapefile (by district name)
district <- district %>% 
  left_join(casestab, by = "KADA_NA")

# Optional: replace zero counts with NA so they appear white on the map
district$cases <- ifelse(district$cases == 0, NA, district$cases)


# --- 3. Prepare color bins and legend ---
colours_bins <- c(1, 50, 200, 350, 500, Inf)
colours_red <- colorBin(
  palette = c("#ffffb2", "#fecc5c", "#fd8d3c", "#f03b20", "#bd0026"),
  domain = NULL,
  na.color = "white",
  bins = colours_bins
)
legend_labels <- c("Zero", "1 - 50", "51 - 200", "201 - 350", "351 - 500", "500+")

# Build custom legend boxes
legend_colors <- lapply(
  seq_along(legend_labels),
  function(i) {
    if (i == 1) {
      paste0('<span style="background-color: white; width: 20px; height: 20px; 
               display: inline-block; margin-right: 5px;"></span>', legend_labels[i])
    } else {
      paste0('<span style="background-color:', colours_red(colours_bins[i]),
             '; width: 20px; height: 20px; display: inline-block; margin-right: 5px;"></span>',
             legend_labels[i])
    }
  }
)


# --- 4. Map based on PLACE OF RESIDENCE ---
district_centroids <- st_centroid(district)

leaflet(district) %>% 
  addProviderTiles("CartoDB.PositronNoLabels", 
                   options = providerTileOptions(noWrap = TRUE)) %>% 
  addPolygons(
    fillColor = ~colours_red(cases),
    fillOpacity = 1,
    weight = 1,
    color = "black",
    label = ~ifelse(is.na(KADA_NA), "No Label", KADA_NA),
    labelOptions = labelOptions(direction = "auto", textsize = "12px",
                                style = list("font-weight" = "bold", "color" = "black"))
  ) %>% 
  addLabelOnlyMarkers(
    data = district_centroids,
    label = ~KADA_NA,
    labelOptions = labelOptions(tileSize = 10, opacity = 1, noHide = TRUE,
                                direction = "center", textsize = "10px",
                                style = list("font-weight" = "bold", "color" = "black",
                                             "background-color" = "transparent", "border" = "none"))
  ) %>%
  addControl(
    html = paste('<div style="background-color: white; padding: 10px;">',
                 '<h4>Number of cases</h4>',
                 '<p>(suspected and confirmed)</p>',
                 paste(legend_colors, collapse = '<br>'), '</div>'),
    position = "topleft"
  ) %>% 
  addMiniMap(toggleDisplay = TRUE)



# ============================
# DHIS2 Facility-based Map
# ============================

# --- 1. Import DHIS2 aggregated Excel ---
dhis2_map_updated <- read_excel("dhis2_map.xlsx")

# --- 2. Merge with shapefile ---
dhis2_district <- district %>%
  left_join(dhis2_map_updated %>% select(MAPID, value), by = "MAPID") %>%
  mutate(cases = value)

# --- 3. Centroids for labeling ---
dhis2_district_centroids <- st_centroid(dhis2_district)

# --- 4. Map based on PLACE OF FACILITY ---
leaflet(dhis2_district) %>% 
  addProviderTiles("CartoDB.PositronNoLabels", 
                   options = providerTileOptions(noWrap = TRUE)) %>% 
  addPolygons(
    fillColor = ~colours_red(cases),
    fillOpacity = 1,
    weight = 1,
    color = "black",
    label = ~ifelse(is.na(KADA_NA), "No Label", KADA_NA),
    labelOptions = labelOptions(direction = "auto", textsize = "12px",
                                style = list("font-weight" = "bold", "color" = "black"))
  ) %>% 
  addLabelOnlyMarkers(
    data = dhis2_district_centroids,   # ✅ fixed typo here
    label = ~KADA_NA,
    labelOptions = labelOptions(tileSize = 10, opacity = 1, noHide = TRUE,
                                direction = "center", textsize = "10px",
                                style = list("font-weight" = "bold", "color" = "black",
                                             "background-color" = "transparent", "border" = "none"))
  ) %>%
  addControl(
    html = paste('<div style="background-color: white; padding: 10px;">',
                 '<h4>Number of cases</h4>',
                 '<p>(suspected and confirmed)</p>',
                 paste(legend_colors, collapse = '<br>'), '</div>'),
    position = "topleft"
  ) %>% 
  addMiniMap(toggleDisplay = TRUE)

#=========================================
# Comparison: Facility vs Residence Cases
#=========================================

# --- 1. Load datasets (replace with your actual import process) ---
health_facility_data <- read.csv("health_facility_cases_u.csv")   # aggregated DHIS2 data
patient_residence_data <- read.csv("patient_residence_cases_u.csv") # aggregated line-list data

# Optional: export shapefile attributes to Excel if needed
write_xlsx(district, "districts.xlsx")


# --- 2. Merge datasets by District ---
# Inner join keeps only districts present in BOTH datasets
merged_data <- health_facility_data %>%
  inner_join(patient_residence_data, by = "District") %>%
  mutate(Difference = Health_Facility_Cases - Patient_Residence_Cases)


# --- 3. Define symmetrical axis limits (centered around 0) ---
max_diff <- max(abs(merged_data$Difference), na.rm = TRUE)


# --- 4. Create categorical variable for labeling ---
merged_data$Case_Type <- factor(
  merged_data$Difference > 0,
  levels = c(TRUE, FALSE),
  labels = c("More Cases at Health Facilities", "More Cases by Patient Residence")
)


# --- 5. Base ggplot chart ---
p <- ggplot(merged_data, aes(
  x = reorder(District, Difference), 
  y = Difference, 
  fill = Case_Type, 
  text = paste0("District: ", District, "<br>Difference: ", Difference)
)) +
  geom_bar(stat = "identity", width = 0.7, show.legend = TRUE) +
  scale_fill_manual(
    values = c("More Cases at Health Facilities" = "#e31a1c",
               "More Cases by Patient Residence" = "#1f78b4"),
    name = "Case Reporting by District"
  ) +
  coord_flip() +
  scale_y_continuous(
    limits = c(-max_diff, max_diff),   # ✅ dynamic limits instead of fixed -400, 400
    labels = scales::comma
  ) +
  labs(
    title = "District-Level Case Differences: Health Facility vs. Patient Residence",
    subtitle = "Positive = More Cases Reported by Health Facility | Negative = More Cases Reported by Patient Residence",
    x = "",
    y = "Difference in Cases"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),
    axis.text.y = element_text(size = 12, face = "bold"),
    axis.text.x = element_text(size = 10, face = "bold"),
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    legend.position = "top"
  )


# --- 6. Convert to interactive Plotly chart ---
plotly_chart <- plotly::ggplotly(p, tooltip = "text")

# --- 7. Display ---
plotly_chart


# Ensure the dataset has centroids for label placement
district_centroids <- st_centroid(district)

# Merge data with shape file
district_map_data <- district %>%
  left_join(merged_data, by = "MAPID")

# Define color bins with 0 as its own bin
colours_bins <- c(-Inf, -200, -100, -50, 0, 0.0001, 50, 100, 200, Inf)  

# Palette: negative = blue, zero = white, positive = red
colours_palette <- colorBin(
  palette = c("#053061", "#2166ac", "#4393c3", "#92c5de", "#ffffff",
              "#f4a582", "#d6604d", "#b2182b", "#67001f"),
  domain = district_map_data$Difference,
  bins = colours_bins,
  na.color = "white"
)


# Legend labels
legend_labels <- c("< -200", "-200 to -100", "-100 to -50", "-50 to 0", 
                   "0 to 50", "50 to 100", "100 to 200", "> 200")

# Legend HTML: red on right, blue on left
legend_html <- paste(
  '<div style="margin-top: 8px;">',
  '<div style="text-align: left; font-size: 12px; color: #053061;"><strong>↑ More cases from patient residence</strong></div>',
  '<div style="text-align: right; font-size: 12px; color: #67001f;"><strong>↑ More cases from health facilities</strong></div>',
  '</div>'
)

# Leaflet map
leaflet(district_map_data) %>% 
  addProviderTiles(provider = "CartoDB.PositronNoLabels", options = providerTileOptions(noWrap = TRUE)) %>% 
  addPolygons(
    fillColor = ~colours_palette(Difference),
    fillOpacity = 0.8,
    weight = 1,
    color = "black",
    label = ~paste0(District, ": ", Difference, " cases"),
    labelOptions = labelOptions(direction = "auto", textsize = "12px",
                                style = list("font-weight" = "bold", "color" = "black"))
  ) %>% 
  addLabelOnlyMarkers(
    data = district_centroids,
    label = ~KADA_NA,
    labelOptions = labelOptions(opacity = 1, noHide = TRUE, direction = "center",
                                textsize = "10px",
                                style = list("font-weight" = "bold", "color" = "black",
                                             "background-color" = "transparent"))
  ) %>%
  addControl(
    html = paste(
      '<div style="background-color: white; padding: 10px; text-align: center; width: 300px;">',
      '<h4 style="margin-bottom: 5px;">District-Level Case Difference</h4>',
      '<h5 style="margin-top: 0; font-weight: normal;">Patient Residence  vs. Health Facility</h5>',
      # Gradient bar: blue → white → red
      '<div style="width: 100%; height: 20px; margin-top: 10px; 
           background: linear-gradient(to right, ',
      '#053061, #2166ac, #4393c3, #92c5de, #ffffff, ',
      '#f4a582, #d6604d, #b2182b, #67001f); border: 1px solid #ccc;"></div>',
      '<div style="display: flex; justify-content: space-between; font-size: 12px; margin-top: 2px;">',
      '<span>-</span><span>0</span><span>+</span>',
      '</div>',
      legend_html,
      '</div>'
    ),
    position = "topleft"
  ) %>% 
  addMiniMap(toggleDisplay = TRUE)

# ---- Prepare population-incidence table ----
# Add population data to the incidence table
casestab <- population %>% 
  left_join(casestab, by = "KADA_NA")

# Replace NA case counts with 0 to avoid division errors
casestab <- casestab %>% 
  mutate(cases = ifelse(is.na(cases), 0, cases))

# Calculate crude incidence per 100,000 population
casestab <- casestab %>% 
  mutate(Incidence = round((cases / Population) * 100000, 2))


# ---- Rapid tests aggregation ----
rapid_tests_count <- cas_final %>%
  filter(tea_ch_lab_test == 2) %>%        # 2 = rapid diagnostic test (RDT)
  group_by(tea_ch_caza) %>%
  summarise(rapid_tests = n(), .groups = "drop")

# Harmonize join key
rapid_tests_count$caza <- rapid_tests_count$tea_ch_caza


# ---- Merge with district shapefile ----
district <- district %>%
  left_join(rapid_tests_count, by = "caza")

# Replace NA values in rapid_tests (districts without RDTs) with 0
district$rapid_tests[is.na(district$rapid_tests)] <- 0

# Ensure `district` is an sf object
district <- st_as_sf(district)

# Compute centroids for bubbles
district_centroids <- st_centroid(district) %>%
  st_transform(st_crs(district))


# ---- Prepare incidence for mapping ----
district <- district %>%
  mutate(
    incidence_for_fill = ifelse(Incidence == 0, NA, Incidence), # handle zeros separately
    incidence_is_zero = Incidence == 0
  )


# ---- Map: Incidence choropleth + RDT bubbles ----
ggplot() +
  # Zero-incidence areas: white fill
  geom_sf(data = filter(district, incidence_is_zero),
          fill = "white", color = "gray40", size = 0.3) +
  
  # Non-zero incidence areas: red gradient
  geom_sf(data = filter(district, !incidence_is_zero),
          aes(fill = incidence_for_fill), color = "gray40", size = 0.3) +
  
  # RDT bubbles at centroids
  geom_sf(data = district_centroids, aes(size = rapid_tests),
          color = "#08519c", fill = "#3182bd",
          alpha = 0.6, shape = 21, stroke = 0.7) +
  
  # Red gradient for incidence
  scale_fill_gradient(
    low = "#fde0dd", high = "#99000d",
    name = "Incidence Rate\n(per 100,000)"
  ) +
  
  # Bubble size scale
  scale_size_continuous(
    range = c(2, 10),
    name = "Rapid Tests"
  ) +
  
  # Titles & caption
  labs(
    title = "District-Level Incidence and Rapid Testing",
    subtitle = "Red intensity = incidence rate; white = zero incidence; blue bubbles = RDT counts",
    caption = "Source: Epidemiological Surveillance Program"
  ) +
  
  # Clean theme
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "right",
    panel.grid = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    plot.title = element_text(face = "bold", size = 16, color = "#2c3e50"),
    plot.subtitle = element_text(size = 12, color = "#34495e"),
    plot.caption = element_text(size = 10, color = "#7f8c8d")
  )
# =====================================================
# ---- END OF SCRIPT ----
# =====================================================





